import TraceRefinement.Circuit.StorageRows
import TraceRefinement.Spec.Storage
import TraceRefinement.Circuit.ResourceMemory
import TraceRefinement.Bridge.Encoding

open PGLApplication (F)
open StarstreamCircuit lean_bridge CircuitRow ExecutionRows ResourceRows
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay update)

namespace TraceRefinement

set_option maxRecDepth 8192

/-- Only initialized token types have meaning. Zero is a valid token type ID. -/
def TokenTypeIds (m : MemoryState) (tokenTypes : Quint.Map CoroutineId Int) : Prop :=
  ∀ c ∈ tokenTypes, ∀ v, m ResourceMemory.tokenTypeIds [coroutineCode c] = some v →
    v = Quint.Map.get tokenTypes c

/-- Zero means detached. A readable nonzero cell records the owner's packed ID. -/
def TokenOwners (m : MemoryState) (owners : Quint.Map CoroutineId CoroutineId) : Prop :=
  ∀ i v, m ResourceMemory.tokenOwners [coroutineCode (.Token i)] = some v →
    (.Token i ∈ owners ↔ v ≠ 0) ∧
    (.Token i ∈ owners → v = coroutineCode (Quint.Map.get owners (.Token i)))

/-- The token-owner RAM preloaded with input token owners at their packed
token addresses and zero-initialized elsewhere.
All other memories come from the transaction's remaining preload. -/
def withTokenOwners (rest : MemoryState) (owners : List UInt32) : MemoryState :=
  fun m a =>
    if m = ResourceMemory.tokenOwners then
      match a with
      | [addr] =>
        if 0 ≤ addr ∧ addr % 4 = 2 then
          match owners[(addr / 4).toNat]? with
          | some owner => some (coroutineCode (.Utxo owner.toNat))
          | none => some 0
        else some 0
      | _ => some 0
    else rest m a

structure Tokens (next : Int) (m : MemoryState) (s : SpecState) : Prop where
  allocator : next = s.state.next_token_id
  tokenTypes : TokenTypeIds m s.state.token_type_ids
  owners : TokenOwners m s.state.token_owners

theorem Tokens.keep {op w m f s} {t : SpecState}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (other : op ≠ .mint ∧ op ≠ .enterMint ∧ op ≠ .attach ∧ op ≠ .setStorage) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (same : t.state.next_token_id = s.state.next_token_id)
    (unchanged : t.state.token_type_ids = s.state.token_type_ids)
    (owners : t.state.token_owners = s.state.token_owners) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f t := by
  refine ⟨(nextTokenStable ⟨other.1, other.2.2.2⟩ sel satisfied).trans (tokens.allocator.trans same.symm), ?_, ?_⟩
  · unfold TokenTypeIds
    rw [unchanged, ResourceMemory.tokenTypesStable ⟨other.2.1, other.2.2.2⟩ sel satisfied replay]
    exact tokens.tokenTypes
  · unfold TokenOwners
    rw [owners, ResourceMemory.ownersStable other.2.2.1 sel replay]
    exact tokens.owners

theorem Tokens.allocate {minting w m f s}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected (constructorCall minting) w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (ctor args) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterConstructor s minting ctor args) := by
  constructor
  · cases minting
    · exact (nextTokenStable (by decide) sel satisfied).trans tokens.allocator
    · exact (mintAllocates sel satisfied).trans (congrArg (·+1) tokens.allocator)
  · unfold TokenTypeIds
    rw [ResourceMemory.tokenTypesStable (by cases minting <;> decide) sel satisfied replay]
    exact tokens.tokenTypes
  · change TokenOwners f s.state.token_owners
    unfold TokenOwners
    rw [ResourceMemory.ownersStable (by cases minting <;> decide) sel replay]
    exact tokens.owners

/-- Minting and input loading write the type at the event owner's address. -/
private theorem TokenTypeIds.write {w m f table target} (types : TokenTypeIds m table)
    (on : EffectPorts.gate w tokenTypeWrite) (replay : Replay m (circuit.events w) f)
    (owner : word w (column "COL_EVENT_OWNER") = coroutineCode target) :
    TokenTypeIds f (Quint.Map.put table target (word w tokenTypeId)) := by
  intro c member v cell
  rw [ResourceMemory.writeTokenType on replay, owner] at cell
  by_cases same : c = target
  · subst c
    simpa using cell.symm
  · have ne : coroutineCode c ≠ coroutineCode target := fun eq => same (coroutineCode_injective eq)
    rw [Quint.Map.get_put_of_ne _ (Ne.symm same)]
    exact types c ((Quint.Map.mem_put ..).mp member |>.resolve_left same) v (by simpa [ne] using cell)

theorem Tokens.enterMint {w m f s}
    (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected .enterMint w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr) (ctor args) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterEnterMint s ctor args (word w tokenTypeId)) := by
  refine ⟨(nextTokenStable (by decide) sel satisfied).trans tokens.allocator, ?_, ?_⟩
  · change TokenTypeIds f (Quint.Map.put s.state.token_type_ids s.state.curr (word w tokenTypeId))
    have on : EffectPorts.gate w tokenTypeWrite := by
      change ((circuit.env w tokenTypeWrite).val : Int) = 1
      rw [tokenTypeGate sel satisfied, ite_eq_left rfl, (loadsOff sel satisfied (by decide)).2, add_zero]; rfl
    exact tokens.tokenTypes.write on replay ((mintOwner sel satisfied).trans curr)
  · change TokenOwners f s.state.token_owners
    unfold TokenOwners
    rw [ResourceMemory.ownersStable (by decide) sel replay]
    exact tokens.owners

/-- A UTXO load leaves both token tables and the token allocator alone. -/
theorem Tokens.loadUtxo {w m f s} (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected .setStorage w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (off : circuit.env w StorageRows.token = 0) (storage) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterSetStorage s storage) := by
  have quiet : circuit.memoryWitness w tokenTypeWrite = 0 := by
    change ((circuit.env w tokenTypeWrite).val : Int) = 0
    rw [tokenTypeGate sel satisfied, ite_eq_right (by decide), show circuit.env w (column "COL_TOKEN_LOAD") = 0 from off, add_zero]
    rfl
  refine ⟨?_, ?_, ?_⟩
  · rw [(StorageRows.allocators sel satisfied).2, show word w StorageRows.token = 0 from
      congrArg (fun x : F => (x.val : Int)) off, Int.add_zero]
    exact tokens.allocator
  · change TokenTypeIds f s.state.token_type_ids
    unfold TokenTypeIds
    rw [(EffectPorts.noWrite replay ResourceMemory.tokenTypeIds tokenTypeWrite quiet (by decide)).1]
    exact tokens.tokenTypes
  · change TokenOwners f s.state.token_owners
    unfold TokenOwners
    rw [ResourceMemory.ownersStable (by decide) sel replay]
    exact tokens.owners

/-- A token load records the type and preserves the preloaded owner. -/
theorem Tokens.loadToken {w m f s} (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected .setStorage w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (on : circuit.env w StorageRows.token = 1) (storage) :
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterSetTokenStorage s storage (word w tokenTypeId)) := by
  have active : EffectPorts.gate w tokenTypeWrite := by
    change ((circuit.env w tokenTypeWrite).val : Int) = 1
    rw [tokenTypeGate sel satisfied, ite_eq_right (by decide), zero_add]
    exact congrArg (fun x : F => (x.val : Int)) on
  refine ⟨?_, ?_, ?_⟩
  · rw [(StorageRows.allocators sel satisfied).2, tokens.allocator, show word w StorageRows.token = 1 from
      congrArg (fun x : F => (x.val : Int)) on]
    rfl
  · apply tokens.tokenTypes.write active replay
    rw [StorageRows.tokenEventOwner sel satisfied on, tokens.allocator]
    rfl
  · change TokenOwners f s.state.token_owners
    unfold TokenOwners
    rw [ResourceMemory.ownersStable (by decide) sel replay]
    exact tokens.owners

/-- The owner port checks detachment and writes the resolved UTXO at the token's address. -/
theorem Tokens.attach {w m f s} (tokens : Tokens (word w (column "COL_NEXT_TOKEN_ID_BEFORE")) m s)
    (sel : Selected .attach w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    {token destination i j : Int} (target : word w callTarget = coroutineCode (resolved s token))
    (owner : word w secondValue = coroutineCode (resolved s destination))
    (isToken : resolved s token = .Token i) (isUtxo : resolved s destination = .Utxo j) :
    resolved s token ∉ s.state.token_owners ∧
    Tokens (word w (column "COL_NEXT_TOKEN_ID_AFTER")) f (afterAttach s token destination) := by
  obtain ⟨zero, write⟩ := ResourceMemory.claim sel satisfied replay
  rw [target, isToken] at zero write
  rw [owner, isUtxo] at write
  refine ⟨?_, (nextTokenStable (by decide) sel satisfied).trans tokens.allocator, ?_, ?_⟩
  · rw [isToken]
    exact fun mem => (tokens.owners _ _ zero).1.mp mem rfl
  · change TokenTypeIds f s.state.token_type_ids
    unfold TokenTypeIds
    rw [ResourceMemory.tokenTypesStable (by decide) sel satisfied replay]
    exact tokens.tokenTypes
  · change TokenOwners f (Quint.Map.put s.state.token_owners (resolved s token) (resolved s destination))
    rw [isToken, isUtxo]
    intro k v cell
    rw [write] at cell
    by_cases same : k = i
    · subst k
      simp [update] at cell
      have live : coroutineCode (.Utxo j) ≠ 0 := by change 4 * j + 1 ≠ 0; omega
      subst v
      simp [live]
    · have ne : coroutineCode (.Token k) ≠ coroutineCode (.Token i) :=
        fun eq => same (CoroutineId.Token.inj (coroutineCode_injective eq))
      simp [update, ne] at cell
      simpa [same, Quint.Map.get_put, Ne.symm same] using tokens.owners k v cell

end TraceRefinement
