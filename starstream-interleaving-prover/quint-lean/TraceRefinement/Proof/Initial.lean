import TraceRefinement.Statement

/-! Initial boundary theorems: the verifier's initial carried state and preloaded
memory satisfy `Represents`, `Preloaded` and `Fresh` for `initialTransaction`. -/

open Veil StarstreamCircuit lean_bridge
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState)
open SignerBridge (Preloaded)
open PGLApplication (F)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192

private def carriedCols := (circuit.continuity.flatMap (·.links)).map Prod.snd

private theorem getElem_map_idxOf {α β : Type} [BEq α] [LawfulBEq α] [Inhabited β]
    (l : List α) (f : α → β) {x : α} (hx : x ∈ l) :
    (l.map f)[l.idxOf x]! = f x := by
  have hlt : l.idxOf x < l.length := List.idxOf_lt_length_iff.mpr hx
  have hlt' : l.idxOf x < (l.map f).length := by simpa using hlt
  rw [getElem!_pos (l.map f) (l.idxOf x) hlt', List.getElem_map, List.getElem_idxOf]

private def initialValue (c : Nat) : Nat :=
  if c = CircuitRow.column "COL_LAST_INPUT_HAS_ABI_BEFORE" then 1
  else if c = CircuitRow.column "COL_NEXT_COORD_ID_BEFORE" then 1
  else if c = CircuitRow.column "COL_COORD_CURSOR_BEFORE" then 1
  else 0

private def initialColumn (methodCount : Nat) (c : Nat) : F :=
  if c = CircuitRow.column "COL_METHOD_DICTIONARY_LEN_BEFORE" then Fin.ofNat _ methodCount
  else if c = CircuitRow.column "COL_LAST_INPUT_HAS_ABI_BEFORE" then 1
  else if c = CircuitRow.column "COL_NEXT_COORD_ID_BEFORE" then 1
  else if c = CircuitRow.column "COL_COORD_CURSOR_BEFORE" then 1
  else 0

/-- The exported vector has one value per carried column: one in three columns and zero elsewhere. -/
private theorem initialCarried_explicit (n : Nat) :
    initialCarried n = carriedCols.map (initialColumn n) := by
  have exported : carriedCols.zip InitialState.emptyDictionary = carriedCols.map (fun c => (c, initialValue c)) ∧
      InitialState.emptyDictionary.length = carriedCols.length := by decide
  have column : InitialState.dictionaryLengthColumn = CircuitRow.column "COL_METHOD_DICTIONARY_LEN_BEFORE" := by
    decide
  unfold initialCarried
  change (carriedCols.zip InitialState.emptyDictionary).map _ = _
  rw [exported.1, List.map_map]
  apply List.map_congr_left
  intro c _
  simp only [Function.comp, column, initialValue, initialColumn]
  split_ifs <;> rfl

private theorem initialCarriedAt (n : Nat) (name : String) (i : Nat)
    (mem : CircuitRow.column (name ++ "_BEFORE") i ∈ carriedCols) :
    ((initialCarried n)[carriedCols.idxOf (CircuitRow.column (name ++ "_BEFORE") i)]!).val =
      (initialColumn n (CircuitRow.column (name ++ "_BEFORE") i)).val := by
  rw [initialCarried_explicit]
  exact congrArg Fin.val (getElem_map_idxOf carriedCols _ mem)

private theorem initialMethodsLen (n : Nat) (small : n < ProtogaLattice.Params.v1Modulus) :
    (registers (initialCarried n)).methods = (n : Int) := by
  have h := initialCarriedAt n "COL_METHOD_DICTIONARY_LEN" 0 (by decide)
  change (((initialCarried n)[carriedCols.idxOf
    (CircuitRow.column ("COL_METHOD_DICTIONARY_LEN" ++ "_BEFORE") 0)]!).val : Int) = n
  have eq : CircuitRow.column ("COL_METHOD_DICTIONARY_LEN" ++ "_BEFORE") 0 =
      CircuitRow.column "COL_METHOD_DICTIONARY_LEN_BEFORE" := rfl
  rw [h, eq]
  simp only [initialColumn, ↓reduceIte]
  change ((n % ProtogaLattice.Params.v1Modulus : Nat) : Int) = n
  rw [Nat.mod_eq_of_lt small]

private theorem initialReg (n : Nat) (name : String) (expected : Int)
    (mem : CircuitRow.column (name ++ "_BEFORE") 0 ∈ carriedCols)
    (neLen : CircuitRow.column (name ++ "_BEFORE") 0 ≠ CircuitRow.column "COL_METHOD_DICTIONARY_LEN_BEFORE")
    (val : ((initialColumn 0 (CircuitRow.column (name ++ "_BEFORE") 0)).val : Int) = expected) :
    (((initialCarried n)[carriedCols.idxOf (CircuitRow.column (name ++ "_BEFORE") 0)]!).val : Int) = expected := by
  rw [initialCarriedAt n name 0 mem]
  have same : initialColumn n (CircuitRow.column (name ++ "_BEFORE") 0) =
      initialColumn 0 (CircuitRow.column (name ++ "_BEFORE") 0) := by
    simp only [initialColumn, neLen, ↓reduceIte]
  rw [same]
  exact val

private theorem initialMemory_ram (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32)
    {m : Nat} (a : List Int)
    (h1 : m ≠ SignerROM.presentROM.memoryId) (h2 : m ≠ SignerROM.keyROM.memoryId)
    (h3 : m ≠ MethodMemory.table) (h4 : m ≠ ResourceMemory.tokenOwners) :
    initialMemory methods signers owners m a = some 0 := by
  unfold initialMemory SignerBridge.withSignerROM withMethodROM withTokenOwners zeroMemory
  cases a with
  | nil => simp [h1, h2, h3, h4]
  | cons x xs =>
    cases xs with
    | nil => simp [h1, h2, h3, h4]
    | cons y ys => simp [h1, h2, h3, h4]

private theorem initialMemory_methodTable (methods : List MethodHash) (signers : List UInt64)
    (owners : List UInt32) {key : Int} (lo : 0 ≤ key) (hi : key < methods.length) (i : Fin 8) :
    initialMemory methods signers owners MethodMemory.table [8 * key + i] =
      some (((methods[key.toNat]'(by omega)) i).toNat : Int) := by
  have h1 : MethodMemory.table ≠ SignerROM.presentROM.memoryId := by decide
  have h2 : MethodMemory.table ≠ SignerROM.keyROM.memoryId := by decide
  have nonneg : 0 ≤ 8 * key + (i : Int) := by omega
  have divEq : ((8 * key + (i : Int)) / 8).toNat = key.toNat := by omega
  have modEq : ((8 * key + (i : Int)) % 8).toNat = i.val := by omega
  have bound : key.toNat < methods.length := by omega
  unfold initialMemory SignerBridge.withSignerROM withMethodROM
  simp only [h1, h2, ↓reduceIte, nonneg, divEq, List.getElem?_eq_getElem bound]
  congr 1
  congr 1
  exact congrArg (fun j => (methods[key.toNat] j).toNat) (Fin.ext modEq)

private def hexValue (c : Char) : Nat := if c.toNat < 58 then c.toNat - 48 else c.toNat - 87

private def hexNat (cs : List Char) : Nat := cs.foldl (fun a c => 16 * a + hexValue c) 0

private theorem hexNat_toDigits (n : Nat) : hexNat (Nat.toDigits 16 n) = n := by
  have digit : ∀ d < 16, hexValue (Nat.digitChar d) = d := by decide
  induction n using Nat.strongRecOn with
  | _ n ih =>
    rw [Nat.toDigits_eq_if (by decide)]
    split
    · simpa [hexNat] using digit n (by assumption)
    · have prev := ih (n / 16) (by omega)
      unfold hexNat at prev ⊢
      rw [List.foldl_append, prev]
      simp only [List.foldl_cons, List.foldl_nil, digit (n % 16) (by omega)]
      omega

private def hexChunk (n : Nat) : List Char :=
  List.replicate (8 - (Nat.toDigits 16 n).length) '0' ++ Nat.toDigits 16 n

private theorem hexNat_chunk (n : Nat) : hexNat (hexChunk n) = n := by
  have pad : ∀ k, List.foldl (fun a c => 16 * a + hexValue c) 0 (List.replicate k '0') = 0 := by
    intro k
    induction k with
    | zero => rfl
    | succ k ih => rw [List.replicate_succ, List.foldl_cons]; exact ih
  have h := hexNat_toDigits n
  unfold hexNat hexChunk at *
  rw [List.foldl_append, pad]
  exact h

private theorem hexChunk_length {n : Nat} (bound : n < 2^32) : (hexChunk n).length = 8 := by
  have le : (Nat.toDigits 16 n).length ≤ 8 :=
    (Nat.length_toDigits_le_iff (by decide) (by decide)).mpr (by omega)
  simp only [hexChunk, List.length_append, List.length_replicate]
  omega

private theorem chunks_inj {f g : Nat → Nat} (l : List Nat)
    (fb : ∀ i ∈ l, f i < 2^32) (gb : ∀ i ∈ l, g i < 2^32)
    (same : l.flatMap (fun i => hexChunk (f i)) = l.flatMap (fun i => hexChunk (g i))) :
    ∀ i ∈ l, f i = g i := by
  induction l with
  | nil => intro _ h; cases h
  | cons x xs ih =>
    simp only [List.flatMap_cons] at same
    obtain ⟨head, tail⟩ := List.append_inj same
      ((hexChunk_length (fb x List.mem_cons_self)).trans (hexChunk_length (gb x List.mem_cons_self)).symm)
    intro i mem
    rcases List.mem_cons.mp mem with rfl | rest
    · rw [← hexNat_chunk (f i), ← hexNat_chunk (g i), head]
    · exact ih (fun j hj => fb j (List.mem_cons_of_mem _ hj)) (fun j hj => gb j (List.mem_cons_of_mem _ hj)) tail i rest

/-- Each limb is written as eight hex digits, so the name determines the hash. -/
theorem decodeMethod_injective : Function.Injective decodeMethod := by
  intro a b same
  have lists := congrArg String.toList same
  simp only [EffectDictionary.decodeMethod, Operands.decodeIdentity, String.toList_ofList] at lists
  have bound (m : MethodHash) : ∀ i ∈ [1, 0, 3, 2, 5, 4, 7, 6],
      (if h : i < 8 then (m ⟨i, h⟩).toNat else 0) < 2^32 := by
    intro i _
    split
    · exact UInt32.toNat_lt _
    · decide
  have limbs := chunks_inj [1, 0, 3, 2, 5, 4, 7, 6] (bound a) (bound b) lists
  funext i
  have eq := limbs i.val (by fin_cases i <;> decide)
  simp only [i.isLt, ↓reduceDIte] at eq
  exact UInt32.toNat_inj.mp eq

private def methodName (methods : List MethodHash) (key : Int) : String :=
  if h : 0 ≤ key ∧ key.toNat < methods.length then decodeMethod (methods[key.toNat]'h.2) else ""

private theorem initialDictionary (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32)
    (nodup : (methods.map decodeMethod).Nodup) :
    EffectDictionary.Dictionary (methodName methods) (initialMemory methods signers owners) methods.length := by
  constructor
  · intro a b la ha lb hb same
    have ba : a.toNat < methods.length := by omega
    have bb : b.toNat < methods.length := by omega
    simp only [methodName, la, ba, lb, bb, and_self, ↓reduceDIte] at same
    have idx : a.toNat = b.toNat := by
      have mapped : (methods.map decodeMethod)[a.toNat]'(by simpa using ba) =
          (methods.map decodeMethod)[b.toNat]'(by simpa using bb) := by
        simpa using same
      exact (List.Nodup.getElem_inj_iff nodup).mp mapped
    omega
  · intro key limbs lo hi cells
    have bound : key.toNat < methods.length := by omega
    simp only [methodName, lo, bound, and_self, ↓reduceDIte, EffectDictionary.decodeMethod]
    apply Operands.decodeIdentity_congr
    intro i
    have cell := cells i
    rw [initialMemory_methodTable methods signers owners lo hi i] at cell
    have eq := Int.ofNat.inj (Option.some.inj cell)
    simp only [i.isLt, ↓reduceDIte]
    exact eq

private theorem mem_ofList {κ ν : Type} [Ord κ] [Std.TransCmp (compare : κ → κ → Ordering)]
    [Std.LawfulEqCmp (compare : κ → κ → Ordering)] [Ord ν] [Std.TransCmp (compare : ν → ν → Ordering)]
    (l : List (κ × ν)) (k : κ) :
    k ∈ Quint.Map.ofList l ↔ ∃ v, (k, v) ∈ l := by
  suffices ∀ m, k ∈ l.foldl (fun m p => Quint.Map.put m p.1 p.2) m ↔ (∃ v, (k, v) ∈ l) ∨ k ∈ m by
    simpa [Quint.Map.ofList, Quint.Map.empty] using this Quint.Map.empty
  intro m
  induction l generalizing m with
  | nil => simp
  | cons p rest ih =>
    simp only [List.foldl_cons, ih, Quint.Map.mem_put, List.mem_cons]
    constructor
    · rintro (⟨v, hv⟩ | rfl | hm)
      · exact .inl ⟨v, .inr hv⟩
      · exact .inl ⟨p.2, .inl rfl⟩
      · exact .inr hm
    · rintro (⟨v, h | hv⟩ | hm)
      · cases h; exact .inr (.inl rfl)
      · exact .inl ⟨v, hv⟩
      · exact .inr (.inr hm)

private theorem get_ofList_of_unique {κ ν : Type} [Ord κ] [Std.TransCmp (compare : κ → κ → Ordering)]
    [Std.LawfulEqCmp (compare : κ → κ → Ordering)] [Ord ν] [Std.TransCmp (compare : ν → ν → Ordering)]
    [Inhabited ν] [DecidableEq κ]
    (l : List (κ × ν)) {k : κ} {v : ν}
    (unique : ∀ w, (k, w) ∈ l → w = v) (mem : (k, v) ∈ l) :
    Quint.Map.get (Quint.Map.ofList l) k = v := by
  suffices ∀ m, (∀ w, (k, w) ∈ l → w = v) → ((k, v) ∈ l ∨ Quint.Map.get m k = v) →
      Quint.Map.get (l.foldl (fun m p => Quint.Map.put m p.1 p.2) m) k = v from
    this Quint.Map.empty unique (.inl mem)
  clear unique mem
  intro m
  induction l generalizing m with
  | nil =>
    intro _ h
    exact h.resolve_left (by simp)
  | cons p rest ih =>
    intro uniq h
    rw [List.foldl_cons]
    apply ih _ (fun w hw => uniq w (List.mem_cons_of_mem p hw))
    by_cases same : p.1 = k
    · right
      have eq : p.2 = v := uniq p.2 (List.mem_cons.mpr (.inl (Prod.ext same.symm rfl)))
      simp only [Quint.Map.get_put, same, ↓reduceIte, eq]
    · rcases h with h | hm
      · rcases List.mem_cons.mp h with heq | hr
        · exact absurd (congrArg Prod.fst heq).symm same
        · exact .inl hr
      · right; simp only [Quint.Map.get_put, same, ↓reduceIte, hm]

private theorem tokenOwnerPairs (owners : List UInt32) (i : Int) (v : CoroutineId) :
    (CoroutineId.Token i, v) ∈ Quint.Set.toList
        (Quint.Set.map (Quint.List.indices (owners.map fun o => (o.toNat : Int)))
          (fun j => (CoroutineId.Token j,
            CoroutineId.Utxo (Quint.List.nth (owners.map fun o => (o.toNat : Int)) j)))) ↔
      ∃ h : 0 ≤ i ∧ i.toNat < owners.length, v = .Utxo (owners[i.toNat]'h.2).toNat := by
  rw [Quint.Set.mem_toList, Quint.Set.mem_map]
  constructor
  · rintro ⟨j, hj, pair⟩
    obtain ⟨lo, hi⟩ := (Quint.List.mem_indices j _).mp hj
    simp only [Quint.List.length, List.length_map] at hi
    cases pair
    have bound : i.toNat < owners.length := by omega
    refine ⟨⟨lo, bound⟩, ?_⟩
    simp [Quint.List.nth_eq, show ¬i < 0 by omega, List.getElem?_eq_getElem bound]
  · rintro ⟨⟨lo, bound⟩, rfl⟩
    refine ⟨i, (Quint.List.mem_indices i _).mpr ⟨lo, by simp [Quint.List.length]; omega⟩, ?_⟩
    simp [Quint.List.nth_eq, show ¬i < 0 by omega, List.getElem?_eq_getElem bound]

private theorem initialTokenOwners (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32) :
    TokenOwners (initialMemory methods signers owners) (initialTransaction owners signers).state.token_owners := by
  intro i v cell
  have h1 : ResourceMemory.tokenOwners ≠ SignerROM.presentROM.memoryId := by decide
  have h2 : ResourceMemory.tokenOwners ≠ SignerROM.keyROM.memoryId := by decide
  have h3 : ResourceMemory.tokenOwners ≠ MethodMemory.table := by decide
  change initialMemory methods signers owners ResourceMemory.tokenOwners [4 * i + 2] = some v at cell
  unfold initialMemory SignerBridge.withSignerROM withMethodROM withTokenOwners at cell
  simp only [h1, h2, h3, ↓reduceIte] at cell
  change (CoroutineId.Token i ∈ Quint.Map.setToMap _ ↔ v ≠ 0) ∧
    (CoroutineId.Token i ∈ Quint.Map.setToMap _ → v = coroutineCode (Quint.Map.get (Quint.Map.setToMap _) (CoroutineId.Token i)))
  unfold Quint.Map.setToMap
  rw [mem_ofList]
  by_cases hi : 0 ≤ i ∧ i.toNat < owners.length
  · have nonneg : 0 ≤ 4 * i + 2 := by omega
    have mod2 : (4 * i + 2) % 4 = 2 := by omega
    have divEq : ((4 * i + 2) / 4).toNat = i.toNat := by omega
    simp only [nonneg, mod2, and_self, ↓reduceIte, divEq, List.getElem?_eq_getElem hi.2] at cell
    have hv : v = coroutineCode (.Utxo (owners[i.toNat]'hi.2).toNat) := (Option.some.inj cell).symm
    have nonzero : v ≠ 0 := by rw [hv]; change 4 * ((owners[i.toNat]'hi.2).toNat : Int) + 1 ≠ 0; omega
    have present : (CoroutineId.Token i, CoroutineId.Utxo (owners[i.toNat]'hi.2).toNat) ∈ _ :=
      (tokenOwnerPairs owners i _).mpr ⟨hi, rfl⟩
    refine ⟨⟨fun _ => nonzero, fun _ => ⟨_, present⟩⟩, fun _ => ?_⟩
    rw [hv, get_ofList_of_unique _ (fun w hw => ((tokenOwnerPairs owners i w).mp hw).2) present]
  · have zero : v = 0 := by
      by_cases nonneg : 0 ≤ 4 * i + 2
      · have mod2 : (4 * i + 2) % 4 = 2 := by omega
        have divEq : ((4 * i + 2) / 4).toNat = i.toNat := by omega
        have oob : owners.length ≤ i.toNat := by omega
        simp only [nonneg, mod2, and_self, ↓reduceIte, divEq, List.getElem?_eq_none oob] at cell
        exact (Option.some.inj cell).symm
      · simp only [nonneg, false_and, ↓reduceIte] at cell
        exact (Option.some.inj cell).symm
    refine ⟨⟨fun ⟨w, hw⟩ => absurd ((tokenOwnerPairs owners i w).mp hw).1 hi, fun nz => absurd zero nz⟩,
      fun ⟨w, hw⟩ => absurd ((tokenOwnerPairs owners i w).mp hw).1 hi⟩

theorem initialFresh (owners : List UInt32) (signers : List UInt64) :
    Fresh (initialTransaction owners signers) :=
  ⟨rfl, .inr ⟨_, _, rfl⟩⟩

theorem initialPreloaded (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32) :
    Preloaded (initialMemory methods signers owners) (initialTransaction owners signers).state.tx_signers :=
  SignerBridge.preload_signers _ signers

/-- The verifier's initial carried state and preloaded memory represent `initialTransaction`. -/
theorem initialRepresented (methods : List MethodHash) (signers : List UInt64) (owners : List UInt32)
    (small : methods.length < ProtogaLattice.Params.v1Modulus)
    (unique : methods.Nodup) :
    Represents (registers (initialCarried methods.length)) (initialMemory methods signers owners)
      (initialTransaction owners signers) := by
  have nodup : (methods.map decodeMethod).Nodup := unique.map decodeMethod_injective
  exact {
  txPhase := initialReg _ "COL_TX_PHASE" 0 (by decide) (by decide) (by decide)
  curr := initialReg _ "COL_CURR" 0 (by decide) (by decide) (by decide)
  currPhase := initialReg _ "COL_CURR_PHASE" 0 (by decide) (by decide) (by decide)
  stack := initialReg _ "COL_CALL_SP" 0 (by decide) (by decide) (by decide)
  head := initialReg _ "COL_EFFECT_HEAD" 0 (by decide) (by decide) (by decide)
  depth := initialReg _ "COL_EFFECT_DEPTH" 0 (by decide) (by decide) (by decide)
  arenaLength := initialReg _ "COL_EFFECT_ARENA_LEN" 0 (by decide) (by decide) (by decide)
  parents := fun _ _ lookup => by cases lookup
  dispatch := by
    rw [initialMethodsLen _ small]
    refine ⟨methodName methods, initialDictionary methods signers owners nodup, ⟨?_, ?_⟩, ?_⟩
    · intro _ _ lookup; cases lookup
    · intro i slot v lo hi cell
      rw [initialMemory_ram _ _ _ _ (by decide) (by decide) (by decide) (by decide)] at cell
      have hv := Option.some.inj cell
      subst v
      simp only [registeredAt]
      exact ⟨(fun h => by cases h), (fun ⟨_, lookup, _⟩ => by cases lookup)⟩
    · intro pending; cases pending
  frames := fun _ _ lookup => by cases lookup
  result := fun waiting => by rcases waiting with h | h <;> cases h
  nextCoord := initialReg _ "COL_NEXT_COORD_ID" 1 (by decide) (by decide) (by decide)
  nextUtxo := initialReg _ "COL_NEXT_UTXO_ID" 0 (by decide) (by decide) (by decide)
  constructorCall := fun entering => by cases entering
  resources := by
    refine ⟨(fun running => by cases running), ?_, ?_, ?_, ?_⟩
    · intro _ _ _ lookup; cases lookup
    · intro key v cell
      rw [initialMemory_ram _ _ _ _ (by decide) (by decide) (by decide) (by decide)] at cell
      have hv := Option.some.inj cell
      subst v
      have empty : (initialTransaction owners signers).state.resource_resolver = Quint.Map.empty := rfl
      simp [empty, Quint.Map.empty]
    · intro _ mem; cases mem
    · intro _
      exact initialReg _ "COL_INSTANCE_DEPTH" 0 (by decide) (by decide) (by decide)
  methodCounts := by
    intro i v cell
    rw [initialMemory_ram _ _ _ _ (by decide) (by decide) (by decide) (by decide)] at cell
    have hv := Option.some.inj cell
    have empty : (initialTransaction owners signers).state.abi_method_count = Quint.Map.empty := rfl
    simp [empty, Quint.Map.empty, ← hv]
  membership := by
    rw [initialMethodsLen _ small]
    refine ⟨methodName methods, initialDictionary methods signers owners nodup, ?_, ?_, ?_⟩
    · intro i g gen _
      rw [initialMemory_ram _ _ _ _ (by decide) (by decide) (by decide) (by decide)] at gen
      exact (Option.some.inj gen).symm
    · intro i k v _ _ cell _
      rw [initialMemory_ram _ _ _ _ (by decide) (by decide) (by decide) (by decide)] at cell
      exact (Option.some.inj cell).symm
    · intro i g gen k lo hi v cell
      rw [initialMemory_ram _ _ _ _ (by decide) (by decide) (by decide) (by decide)] at gen cell
      have hg := Option.some.inj gen
      have hv := Option.some.inj cell
      have empty : (initialTransaction owners signers).state.enabled_methods = Quint.Map.empty := rfl
      simp [empty, Quint.Map.empty, ← hg, ← hv]
  tokens := by
    refine ⟨initialReg _ "COL_NEXT_TOKEN_ID" 0 (by decide) (by decide) (by decide), ?_,
      initialTokenOwners methods signers owners⟩
    intro c mem
    have empty : (initialTransaction owners signers).state.token_type_ids = Quint.Map.empty := rfl
    rw [empty] at mem
    simp [Quint.Map.empty] at mem
  programCall := fun entering => by cases entering
  lastInput := by
    intro _
    have ready : lastInputHasAbi (initialTransaction owners signers) = true := rfl
    simp only [ready, ↓reduceIte]
    exact initialReg _ "COL_LAST_INPUT_HAS_ABI" 1 (by decide) (by decide) (by decide)
  output :=
    ⟨initialReg _ "COL_OUTPUT_CURSOR" 0 (by decide) (by decide) (by decide),
     initialReg _ "COL_ABI_READ_REMAINING" 0 (by decide) (by decide) (by decide),
     initialReg _ "COL_ABI_READ_ORDINAL" 0 (by decide) (by decide) (by decide),
     initialReg _ "COL_COORD_CURSOR" 1 (by decide) (by decide) (by decide)⟩
  abiMethods := by
    rw [initialMethodsLen _ small]
    refine ⟨methodName methods, initialDictionary methods signers owners nodup, ?_⟩
    intro _ mem
    have empty : (initialTransaction owners signers).state.abi_registrations = Quint.Map.empty := rfl
    rw [empty] at mem
    simp [Quint.Map.empty] at mem }

end TraceRefinement.Proof
