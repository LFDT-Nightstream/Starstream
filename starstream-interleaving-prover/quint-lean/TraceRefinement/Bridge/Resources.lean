import TraceRefinement.Circuit.ResourceMemory
import TraceRefinement.Bridge.Encoding
import TraceRefinement.Spec.Invocations

open StarstreamCircuit lean_bridge CircuitRow ExecutionRows ResourceRows
open ProtogaLattice.Protocols.Memory.MemoryTrace (MemoryState Replay update)

namespace TraceRefinement

set_option maxRecDepth 8192

/-- The exported resource handoff must cover exactly the slots Quint visits. -/
theorem resourceSlotsEq : (resourceSlots : Int) = «starstream::RESOURCE_SLOTS» := by decide

/-- Index zero is the entry coordinator, which has no instance RAM slot. Nested
instances are stored at their Quint indices, starting at one. -/
def InstanceCells (m : MemoryState) (stack : List CoroutineId) : Prop :=
  ∀ (i : Nat) (c : CoroutineId), 0 < i → stack[i]? = some c →
    ∀ v, m ResourceMemory.instances [i] = some v → v = coroutineCode c

/-- Each stacked UTXO has its active bit set. -/
def ActiveUtxos (m : MemoryState) (stack : List CoroutineId) : Prop :=
  ∀ i, CoroutineId.Utxo i ∈ stack → m ResourceMemory.activeInstances [coroutineCode (.Utxo i)] = some 1

private theorem ActiveUtxos.push {m f : MemoryState} {stack c} (h : ActiveUtxos m stack)
    (write : f ResourceMemory.activeInstances =
      update m ResourceMemory.activeInstances [coroutineCode c] 1 ResourceMemory.activeInstances) :
    ActiveUtxos f (stack ++ [c]) := by
  intro i mem
  rw [write]
  by_cases same : CoroutineId.Utxo i = c
  · subst c; simp [update]
  · simpa [update, mt coroutineCode_injective same] using h i (by simpa [same] using mem)

/-- Uniqueness ensures popping an invocation cannot release one suspended below it. -/
private theorem ActiveUtxos.pop {m f : MemoryState} {stack : List CoroutineId} {c}
    (h : ActiveUtxos m (stack ++ [c])) (unique : UniqueUtxos (stack ++ [c]))
    (write : f ResourceMemory.activeInstances =
      update m ResourceMemory.activeInstances [coroutineCode c] 0 ResourceMemory.activeInstances) :
    ActiveUtxos f stack := by
  intro i mem
  have diff : CoroutineId.Utxo i ≠ c := by
    rintro rfl
    have once := unique i
    have pos := List.count_pos_iff.mpr mem
    simp [List.count_append] at once
    omega
  simpa [write, update, mt coroutineCode_injective diff] using h i (by simp [mem])

def resolverAddress (key : ResourceKey) := [coroutineCode key.holder, key.handle]

/-- Each readable resolver cell agrees with both membership and the bound instance. -/
def Resolver (m : MemoryState) (bindings : Quint.Map ResourceKey CoroutineId) : Prop :=
  ∀ key v, m ResourceMemory.resolver (resolverAddress key) = some v →
    (key ∈ bindings ↔ v ≠ 0) ∧ (key ∈ bindings → v = coroutineCode (Quint.Map.get bindings key))

structure Resources (depth : Int) (m : MemoryState) (s : SpecState) : Prop where
  count : s.state.tx_phase = .Running → (s.state.instance_stack.length : Int) = depth + 1
  cells : InstanceCells m s.state.instance_stack
  resolver : Resolver m s.state.resource_resolver
  active : ActiveUtxos m s.state.instance_stack
  loading : s.state.tx_phase = .Loading → depth = 0

theorem Resources.idle {w m f s c i} (r : Resources (word w instanceDepthBefore) m s)
    (sel : Selected .callMethod w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (target : word w callTarget = coroutineCode c) (utxo : c = .Utxo i) :
    c ∉ s.state.instance_stack := by
  subst c
  intro mem
  have idle := (ResourceMemory.activate (by decide) sel satisfied replay).1
  rw [target, r.active i mem] at idle
  contradiction

private theorem Resources.activeStable {op w m f s} (r : Resources (word w instanceDepthBefore) m s)
    (noPush : ¬pushesInstance op) (noPop : ¬pops op) (sel : Selected op w)
    (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f) :
    ActiveUtxos f s.state.instance_stack := by
  unfold ActiveUtxos
  rw [ResourceMemory.activeStable noPush noPop sel satisfied replay]
  exact r.active

theorem Resolver.bind {m bindings key target} {f : MemoryState} (r : Resolver m bindings)
    (live : coroutineCode target ≠ 0)
    (write : f ResourceMemory.resolver =
      update m ResourceMemory.resolver (resolverAddress key) (coroutineCode target) ResourceMemory.resolver) :
    Resolver f (Quint.Map.put bindings key target) := by
  intro k v cell
  rw [write] at cell
  by_cases same : k = key
  · subst k
    simp [update] at cell
    subst v
    simp [live]
  · have other : resolverAddress k ≠ resolverAddress key := by
      intro eq
      simp only [resolverAddress, List.cons.injEq, and_true] at eq
      have holder := coroutineCode_injective eq.1
      have handle := eq.2
      cases k; cases key; simp_all
    simp [update, other] at cell
    simpa [same, Quint.Map.get_put, Ne.symm same] using r k v cell

/-- When the instance stack stays put, only the resolver needs a new proof. -/
theorem Resources.keepInstances {op w m f s} {t : SpecState} (r : Resources (word w instanceDepthBefore) m s)
    (ordinary : ¬pushesInstance op ∧ ¬pops op)
    (sel : Selected op w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (tx : t.state.tx_phase = s.state.tx_phase) (stack : t.state.instance_stack = s.state.instance_stack)
    (bindings : Resolver f t.state.resource_resolver) : Resources (word w instanceDepthAfter) f t := by
  obtain ⟨noPush, noPop⟩ := ordinary
  refine ⟨?_, ?_, bindings, ?_, ?_⟩
  · rw [stack, tx, ResourceRows.depth sel satisfied, ite_eq_right noPush, ite_eq_right noPop]
    simpa using r.count
  · rw [stack]; unfold InstanceCells; rw [ResourceMemory.stable noPush sel satisfied replay]; exact r.cells
  · rw [stack]; exact r.activeStable noPush noPop sel satisfied replay
  · rw [tx, ResourceRows.depth sel satisfied, ite_eq_right noPush, ite_eq_right noPop]
    simpa using r.loading

theorem Resources.keep {op w m f s} {t : SpecState} (r : Resources (word w instanceDepthBefore) m s)
    (ordinary : ¬pushesInstance op ∧ ¬pops op ∧ ¬binds op ∧ op ≠ .enterCall) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f)
    (tx : t.state.tx_phase = s.state.tx_phase) (stack : t.state.instance_stack = s.state.instance_stack)
    (bindings : t.state.resource_resolver = s.state.resource_resolver) :
    Resources (word w instanceDepthAfter) f t := by
  obtain ⟨noPush, noPop, noBind, other⟩ := ordinary
  refine r.keepInstances ⟨noPush, noPop⟩ sel satisfied replay tx stack ?_
  rw [bindings]
  unfold Resolver
  rw [ResourceMemory.resolverStable noBind other sel satisfied replay]
  exact r.resolver

/-- Quint appends the entry coordinator at index zero. The circuit omits this
instance, so its depth remains zero and no instance RAM cell is needed. -/
theorem Resources.beginExecution {w m f s} {t : SpecState} (r : Resources (word w instanceDepthBefore) m s)
    (sel : Selected .beginExecution w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (loading : s.state.tx_phase = .Loading) (running : t.state.tx_phase = .Running)
    (stack : t.state.instance_stack = [.Coord s.state.next_coordinator_id])
    (bindings : t.state.resource_resolver = s.state.resource_resolver) :
    Resources (word w instanceDepthAfter) f t := by
  constructor
  · rw [stack, ResourceRows.depth sel satisfied, r.loading loading, ite_eq_right (by decide), ite_eq_right (by decide)]
    simp
  · rw [stack]
    intro i c pos lookup
    rw [List.getElem?_eq_none (by simp; omega)] at lookup
    contradiction
  · rw [bindings]
    unfold Resolver
    rw [ResourceMemory.resolverStable (by decide) (by decide) sel satisfied replay]
    exact r.resolver
  · rw [stack]; simp [ActiveUtxos]
  · rw [running]; intro h; cases h

/-- Constructors and program calls push the resolved callee without changing any handles. -/
theorem Resources.push {op w m f s} {t : SpecState} {callee : CoroutineId}
    (r : Resources (word w instanceDepthBefore) m s)
    (pushing : pushesInstance op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (running : s.state.tx_phase = .Running)
    (target : word w callTarget = coroutineCode callee)
    (tx : t.state.tx_phase = s.state.tx_phase)
    (stack : t.state.instance_stack = s.state.instance_stack ++ [callee])
    (bindings : t.state.resource_resolver = s.state.resource_resolver) :
    Resources (word w instanceDepthAfter) f t := by
  have noPop : ¬pops op := by cases op <;> first | exact absurd pushing (by decide) | decide
  have noBind : ¬binds op := by cases op <;> first | exact absurd pushing (by decide) | decide
  have addr : word w instanceDepthAfter = s.state.instance_stack.length := by
    rw [ResourceRows.depth sel satisfied, r.count running, ite_eq_left pushing, ite_eq_right noPop]; simp
  constructor
  · intro _
    simp [stack, addr]
  · intro i c pos lookup v cell
    rw [stack] at lookup
    rw [ResourceMemory.writeInstance pushing sel satisfied replay, addr] at cell
    by_cases old : i < s.state.instance_stack.length
    · rw [List.getElem?_append_left old] at lookup
      exact r.cells i c pos lookup v (by simpa [Nat.ne_of_lt old] using cell)
    · have bound := (List.getElem?_eq_some_iff.mp lookup).choose
      simp at bound
      have last : i = s.state.instance_stack.length := by omega
      subst i
      simp at lookup cell
      rw [← lookup, ← cell]
      exact target
  · rw [bindings]
    unfold Resolver
    rw [ResourceMemory.resolverStable noBind (by intro h; subst op; exact absurd pushing (by decide)) sel satisfied replay]
    exact r.resolver
  · rw [stack]
    have write := (ResourceMemory.activate pushing sel satisfied replay).2
    rw [target] at write
    exact r.active.push write
  · rw [tx, running]; intro h; cases h

private theorem Resources.pop {op w m f s} (r : Resources (word w instanceDepthBefore) m s)
    (receives : pops op) (sel : Selected op w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (running : s.state.tx_phase = .Running)
    (unique : UniqueUtxos s.state.instance_stack) :
    word w value = coroutineCode («utils::last» s.state.instance_stack) ∧
    «utils::last» s.state.instance_stack ∈ s.state.instance_stack ∧
    ActiveUtxos f («utils::pop_last» s.state.instance_stack) ∧
    ((«utils::pop_last» s.state.instance_stack).length : Int) = word w instanceDepthAfter + 1 ∧
    InstanceCells f («utils::pop_last» s.state.instance_stack) := by
  have other : ¬pushesInstance op := by rcases receives with rfl | rfl <;> decide
  have dec := ResourceRows.depth sel satisfied
  rw [ite_eq_right other, ite_eq_left receives] at dec
  have nonneg : 0 ≤ word w instanceDepthAfter := Int.natCast_nonneg _
  have count := r.count running
  have pos : 0 < word w instanceDepthBefore := by omega
  obtain ⟨read, write⟩ := ResourceMemory.release receives sel satisfied replay
  have index : ((s.state.instance_stack.length - 1 : Nat) : Int) = word w instanceDepthBefore := by omega
  have last : s.state.instance_stack[s.state.instance_stack.length - 1]? =
      some («utils::last» s.state.instance_stack) := by
    have idx : ((s.state.instance_stack.length : Int) - 1).toNat = s.state.instance_stack.length - 1 := by omega
    simp [«utils::last», Quint.List.nth, Quint.List.length, idx, List.getD_eq_getElem?_getD,
      show ¬(s.state.instance_stack.length : Int) - 1 < 0 by omega]
    rw [List.getElem?_eq_getElem (by omega)]; rfl
  have id := r.cells _ _ (by omega : 0 < s.state.instance_stack.length - 1) last _
    (by rw [index]; exact read)
  rw [id] at write
  have split : «utils::pop_last» s.state.instance_stack ++ [«utils::last» s.state.instance_stack] =
      s.state.instance_stack := by
    rw [popLast, ← List.dropLast_eq_take]
    exact List.dropLast_append_getLast? _ (by rw [List.getLast?_eq_getElem?]; exact last)
  refine ⟨id, List.mem_of_getElem? last, ActiveUtxos.pop (by rw [split]; exact r.active) (by rw [split]; exact unique) write, ?_, ?_⟩
  · rw [popLast, List.length_take]; omega
  rw [popLast]
  unfold InstanceCells
  rw [ResourceMemory.stable other sel satisfied replay]
  intro i c pos lookup
  rw [List.getElem?_take] at lookup
  split at lookup
  · exact r.cells i c pos lookup
  · cases lookup

theorem Resources.receive {w m f s} (r : Resources (word w instanceDepthBefore) m s)
    (sel : Selected .receiveCallResult w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (running : s.state.tx_phase = .Running) (unique : UniqueUtxos s.state.instance_stack) (result) :
    Resources (word w instanceDepthAfter) f (afterReceive s result) := by
  obtain ⟨_, _, active, count, cells⟩ := r.pop (Or.inl rfl) sel satisfied replay running unique
  refine ⟨fun _ => count, cells, ?_, active, fun h => nomatch running.symm.trans h⟩
  unfold Resolver
  rw [ResourceMemory.resolverStable (by decide) (by intro h; cases h) sel satisfied replay]
  exact r.resolver

theorem Resources.receiveHandle {w m f s} (r : Resources (word w instanceDepthBefore) m s)
    (sel : Selected .receiveNewResourceHandle w) (satisfied : circuit.Sat w)
    (replay : Replay m (circuit.events w) f) (running : s.state.tx_phase = .Running)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr)
    (idle : CoroutineId.Coord 0 ∉ s.state.instance_stack)
    (unique : UniqueUtxos s.state.instance_stack) :
    handleKey s (word w handle) ∉ s.state.resource_resolver ∧
    Resources (word w instanceDepthAfter) f (afterReceiveHandle s (word w handle)) := by
  obtain ⟨id, last, active, count, cells⟩ := r.pop (Or.inr rfl) sel satisfied replay running unique
  -- Zero means unbound, and only the transaction context, which is never an instance, packs to zero.
  have live : coroutineCode («utils::last» s.state.instance_stack) ≠ 0 := fun zero =>
    idle (coroutineCode_injective (b := .Coord 0) zero ▸ last)
  have addr : [word w holder, word w handle] = resolverAddress (handleKey s (word w handle)) := by
    unfold holder
    rw [(handlePhase sel satisfied).2.2, curr]; rfl
  obtain ⟨zero, write⟩ := ResourceMemory.bindFresh (by decide) sel satisfied replay
  rw [addr] at zero write
  rw [id] at write
  exact ⟨fun mem => (r.resolver _ _ zero).1.mp mem rfl, fun _ => count, cells, r.resolver.bind live write, active, fun h => nomatch running.symm.trans h⟩

/-- The source read justifies Quint's map lookup. The fresh handle aliases the same instance. -/
theorem Resources.upcast {w m f s} (r : Resources (word w instanceDepthBefore) m s)
    (sel : Selected .upcast w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr) :
    handleKey s (word w secondHandle) ∈ s.state.resource_resolver ∧
    handleKey s (word w handle) ∉ s.state.resource_resolver ∧
    Resources (word w instanceDepthAfter) f (afterUpcast s (word w secondHandle) (word w handle)) := by
  obtain ⟨who, same⟩ := upcastBinding sel satisfied
  have addr (c) : [word w holder, word w c] = resolverAddress (handleKey s (word w c)) := by
    rw [who, curr]; rfl
  have read := ResourceMemory.upcastSource sel satisfied replay
  obtain ⟨zero, write⟩ := ResourceMemory.bindFresh (by decide) sel satisfied replay
  rw [addr] at read zero write
  have live := upcastBound sel satisfied
  have src := r.resolver _ _ read
  have bound := src.1.mpr live
  have target := src.2 bound
  rw [same, target] at write
  refine ⟨bound, fun mem => (r.resolver _ _ zero).1.mp mem rfl, ?_, ?_, r.resolver.bind (target ▸ live) write,
    r.activeStable (by decide) (by decide) sel satisfied replay, ?_⟩
  · rw [ResourceRows.depth sel satisfied, ite_eq_right (by decide), ite_eq_right (by decide)]
    simpa [afterUpcast] using r.count
  · unfold InstanceCells
    rw [ResourceMemory.stable (by decide) sel satisfied replay]
    exact r.cells
  · rw [ResourceRows.depth sel satisfied, ite_eq_right (by decide), ite_eq_right (by decide)]
    simpa [afterUpcast] using r.loading

/-- The callback consumes the owner's packed ID and binds a fresh token-local handle. -/
theorem Resources.enterAttach {w m f s} (r : Resources (word w instanceDepthBefore) m s)
    (sel : Selected .enterAttach w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr)
    (owner : «starstream::is_utxo» (Quint.Map.get s.state.token_owners s.state.curr) = true)
    (pending : word w (column "COL_PENDING_VALUE_BEFORE") =
      coroutineCode (Quint.Map.get s.state.token_owners s.state.curr)) :
    handleKey s (word w handle) ∉ s.state.resource_resolver ∧
    Resources (word w instanceDepthAfter) f (afterEnterAttach s (word w handle) (word w tokenTypeId)) := by
  obtain ⟨who, same, _⟩ := enterAttachBinding sel satisfied
  have addr : [word w holder, word w handle] = resolverAddress (handleKey s (word w handle)) := by
    rw [who, curr]; rfl
  obtain ⟨zero, write⟩ := ResourceMemory.bindFresh (by decide) sel satisfied replay
  rw [addr] at zero write
  rw [same, pending] at write
  have live : coroutineCode (Quint.Map.get s.state.token_owners s.state.curr) ≠ 0 := by
    intro zero
    rw [coroutineCode_injective (b := .Coord 0) zero] at owner
    cases owner
  refine ⟨fun mem => (r.resolver _ _ zero).1.mp mem rfl, ?_, ?_, r.resolver.bind live write,
    r.activeStable (by decide) (by decide) sel satisfied replay, ?_⟩
  · rw [ResourceRows.depth sel satisfied, ite_eq_right (by decide), ite_eq_right (by decide)]
    simpa [afterEnterAttach] using r.count
  · unfold InstanceCells
    rw [ResourceMemory.stable (by decide) sel satisfied replay]
    exact r.cells
  · rw [ResourceRows.depth sel satisfied, ite_eq_right (by decide), ite_eq_right (by decide)]
    simpa [afterEnterAttach] using r.loading

/-- The two nonzero reads establish both map memberships before either Quint lookup. -/
theorem Resources.attach {w m f s} (r : Resources (word w instanceDepthBefore) m s)
    (sel : Selected .attach w) (satisfied : circuit.Sat w) (replay : Replay m (circuit.events w) f)
    (curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.state.curr) :
    handleKey s (word w handle) ∈ s.state.resource_resolver ∧
    handleKey s (word w secondHandle) ∈ s.state.resource_resolver ∧
    word w callTarget = coroutineCode (resolved s (word w handle)) ∧
    word w secondValue = coroutineCode (resolved s (word w secondHandle)) ∧
    (∃ i, resolved s (word w handle) = .Token i) ∧
    (∃ j, resolved s (word w secondHandle) = .Utxo j) := by
  obtain ⟨who, same, _⟩ := attachBinding sel satisfied
  obtain ⟨i, token⟩ := attachTarget sel satisfied
  obtain ⟨j, owner⟩ := attachOwner sel satisfied
  obtain ⟨first, second⟩ := ResourceMemory.attachReads sel satisfied replay
  rw [who, curr, same] at first
  rw [who, curr] at second
  have src := r.resolver (handleKey s (word w handle)) _ first
  have dst := r.resolver (handleKey s (word w secondHandle)) _ second
  have a := src.1.mpr (by omega)
  have b := dst.1.mpr (by omega)
  exact ⟨a, b, src.2 a, dst.2 b, ⟨i, coroutineCode_injective ((src.2 a).symm.trans token)⟩,
    ⟨j, coroutineCode_injective ((dst.2 b).symm.trans owner)⟩⟩

end TraceRefinement
