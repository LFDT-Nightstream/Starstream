import TraceRefinement.Spec.ResourceTypes

open Veil lean_bridge

namespace TraceRefinement

/-- A UTXO running its own body is the top instance and has no suspended
invocation below it. An effect handler can run on behalf of an older instance. -/
def OwnTurn (ids : List CoroutineId) (c : CoroutineId) (phase : CurrPhase) : Prop :=
  Resting phase → phase ≠ .EffectHandlerExecuting →
    ∀ i, c = .Utxo i → c ∈ ids ∧ c ∉ ids.dropLast

/-- Read frames newest first. An effect frame saves a turn without pushing
an instance. Every other frame saves a turn on the preceding stack. -/
def SavedTurns : List CallFrame → List CoroutineId → Prop
  | [], _ => True
  | frame :: rest, ids =>
    let prev := if frame.kind = .EffectCall then ids else ids.dropLast
    OwnTurn prev frame.caller frame.saved_phase ∧ SavedTurns rest prev

def Receiving (p : CurrPhase) := p = .NewResourceHandlePending ∨ p = .CallResultPending

def LiveOn (life : Quint.Map CoroutineId UtxoLifecycle) (ids : List CoroutineId) :=
  ∀ i, CoroutineId.Utxo i ∈ ids → Quint.Map.get life (.Utxo i) = .Live

/-- No UTXO has two invocations on the instance stack. -/
def UniqueUtxos (ids : List CoroutineId) : Prop := ∀ i, ids.count (.Utxo i) ≤ 1

/-- Return can consume the top UTXO. It stays on the instance stack until
the matching receive, while every suspended UTXO must remain live. -/
structure Invocations (s : SpecState) : Prop where
  turn : OwnTurn s.state.instance_stack s.state.curr s.state.curr_cid_phase
  saved : SavedTurns s.state.call_stack.reverse s.state.instance_stack
  below : LiveOn s.state.utxo_lifecycle s.state.instance_stack.dropLast
  live : ¬Receiving s.state.curr_cid_phase → LiveOn s.state.utxo_lifecycle s.state.instance_stack
  unique : UniqueUtxos s.state.instance_stack

theorem Resting.noReceive {p} (h : Resting p) : ¬Receiving p :=
  fun r => r.elim h.2.2.2 h.2.2.1

theorem LiveOn.below {life ids} (h : LiveOn life ids) : LiveOn life ids.dropLast :=
  fun i mem => by
    rw [List.dropLast_eq_take] at mem
    exact h i (List.mem_of_mem_take mem)

theorem LiveOn.allocate {life ids c} (h : LiveOn life ids) :
    LiveOn (Quint.Map.put life c .Live) ids := by
  intro i mem
  by_cases same : c = .Utxo i
  · rw [same, Quint.Map.get_put_self]
  · rw [Quint.Map.get_put_of_ne _ same]; exact h i mem

theorem Invocations.current {s} (inv : Invocations s) (rest : Resting s.state.curr_cid_phase)
    (body : s.state.curr_cid_phase ≠ .EffectHandlerExecuting) {i} (who : s.state.curr = .Utxo i) :
    Quint.Map.get s.state.utxo_lifecycle s.state.curr = .Live := by
  have mem := (inv.turn rest body i who).1
  rw [who] at mem ⊢
  exact inv.live rest.noReceive i mem

theorem Invocations.same {s t} (inv : Invocations s)
    (stack : t.state.call_stack = s.state.call_stack)
    (ids : t.state.instance_stack = s.state.instance_stack)
    (curr : t.state.curr = s.state.curr) (phase : t.state.curr_cid_phase = s.state.curr_cid_phase)
    (keep : ∀ xs, LiveOn s.state.utxo_lifecycle xs → LiveOn t.state.utxo_lifecycle xs) :
    Invocations t := by
  constructor <;> simp only [stack, ids, curr, phase]
  · exact inv.turn
  · exact inv.saved
  · exact keep _ inv.below
  · exact fun h => keep _ (inv.live h)
  · exact inv.unique

theorem Invocations.move {s t} (inv : Invocations s) (rest : Resting s.state.curr_cid_phase)
    (body : s.state.curr_cid_phase ≠ .EffectHandlerExecuting)
    (stack : t.state.call_stack = s.state.call_stack)
    (ids : t.state.instance_stack = s.state.instance_stack)
    (curr : t.state.curr = s.state.curr) (life : t.state.utxo_lifecycle = s.state.utxo_lifecycle) :
    Invocations t := by
  constructor <;> simp only [stack, ids, curr, life]
  · exact fun _ _ => inv.turn rest body
  · exact inv.saved
  · exact inv.below
  · exact fun _ => inv.live rest.noReceive
  · exact inv.unique

theorem Invocations.call {s t} (inv : Invocations s) {frame : CallFrame} {target}
    (rest : Resting s.state.curr_cid_phase) (kind : frame.kind ≠ .EffectCall)
    (caller : frame.caller = s.state.curr) (phase : frame.saved_phase = s.state.curr_cid_phase)
    (curr : t.state.curr = target)
    (stack : t.state.call_stack = s.state.call_stack ++ [frame])
    (ids : t.state.instance_stack = s.state.instance_stack ++ [target])
    (keep : LiveOn s.state.utxo_lifecycle s.state.instance_stack →
      LiveOn t.state.utxo_lifecycle s.state.instance_stack)
    (callee : ∀ i, target = .Utxo i → target ∉ s.state.instance_stack ∧
      Quint.Map.get t.state.utxo_lifecycle target = .Live) : Invocations t := by
  have old := keep (inv.live rest.noReceive)
  constructor
  · rw [curr, ids]
    intro _ _ i eq
    exact ⟨by simp, by rw [List.dropLast_concat]; exact (callee i eq).1⟩
  · simp only [stack, ids, List.reverse_append, List.reverse_singleton, List.singleton_append,
      SavedTurns, ite_eq_right kind, List.dropLast_concat, caller, phase]
    exact ⟨inv.turn, inv.saved⟩
  · rw [ids, List.dropLast_concat]; exact old
  · rw [ids]
    intro _ i mem
    rcases List.mem_append.mp mem with prev | last
    · exact old i prev
    · have eq := (List.mem_singleton.mp last).symm
      rw [← eq]; exact (callee i eq).2
  · rw [ids]
    intro i
    rw [List.count_append]
    by_cases eq : target = .Utxo i
    · rw [← eq, List.count_eq_zero_of_not_mem (callee i eq).1]; simp
    · have old := inv.unique i
      simpa [List.count_singleton, eq] using old

private theorem SavedTurns.result {stack ids} (h : SavedTurns (List.reverse stack) ids)
    (nonempty : 0 < stack.length) (result : List Int) :
    SavedTurns (stack.set (stack.length - 1) { «utils::last» stack with expected_result := result }).reverse ids := by
  rw [setLast nonempty]
  conv at h => lhs; rw [← snoc nonempty]
  simpa only [List.reverse_append, List.reverse_singleton, List.singleton_append, SavedTurns] using h

theorem Invocations.pop {s t} (inv : Invocations s) (nonempty : 0 < s.state.call_stack.length)
    (stack : t.state.call_stack = s.state.call_stack.take (s.state.call_stack.length - 1))
    (ids : t.state.instance_stack = if («utils::last» s.state.call_stack).kind = .EffectCall
        then s.state.instance_stack else s.state.instance_stack.dropLast)
    (curr : t.state.curr = («utils::last» s.state.call_stack).caller)
    (phase : t.state.curr_cid_phase = («utils::last» s.state.call_stack).saved_phase)
    (live : LiveOn t.state.utxo_lifecycle t.state.instance_stack) : Invocations t := by
  have saved := inv.saved
  rw [← snoc nonempty, List.reverse_append, List.reverse_singleton, List.singleton_append,
    SavedTurns, ← ids] at saved
  refine ⟨by rw [curr, phase]; exact saved.1, by rw [stack]; exact saved.2, live.below, fun _ => live, ?_⟩
  rw [ids]
  intro i
  split
  · exact inv.unique i
  · exact Nat.le_trans ((List.dropLast_sublist _).count_le _) (inv.unique i)

theorem Invocations.raise {s} (inv : Invocations s) (rest : Resting s.state.curr_cid_phase)
    (effect args) : Invocations (afterRaise s effect args) := by
  refine ⟨fun r => (r.1 rfl).elim, ?_, inv.below, fun _ => inv.live rest.noReceive, inv.unique⟩
  simp only [afterRaise, List.reverse_append, List.reverse_singleton, List.singleton_append, SavedTurns, ite_true]
  exact ⟨inv.turn, inv.saved⟩

theorem Invocations.exit {s} (inv : Invocations s) (nonempty : 0 < s.state.call_stack.length)
    (phase : s.state.curr_cid_phase = .EffectHandlerExecuting) (result) : Invocations (afterExit s result) :=
  ⟨fun r => (r.2.1 rfl).elim, by rw [stackAfterExit]; exact inv.saved.result nonempty result,
    inv.below, fun _ => inv.live (by rw [phase]; simp [Receiving]), inv.unique⟩

theorem Invocations.finish {s} (inv : Invocations s) (nonempty : 0 < s.state.call_stack.length)
    (rest : Resting s.state.curr_cid_phase) (body : s.state.curr_cid_phase ≠ .EffectHandlerExecuting)
    (result) : Invocations (afterReturn s result) := by
  have pending : Receiving (afterReturn s result).state.curr_cid_phase := by
    simp only [afterReturn]; split <;> simp [Receiving]
  refine ⟨fun r => (r.noReceive pending).elim, by rw [stackAfterReturn]; exact inv.saved.result nonempty result,
    ?_, fun h => (h pending).elim, inv.unique⟩
  intro i mem
  have other : s.state.curr ≠ .Utxo i := fun eq => (inv.turn rest body i eq).2 (eq.symm ▸ mem)
  simp only [afterReturn]
  split
  · rw [Quint.Map.get_put_of_ne _ other]; exact inv.below i mem
  · exact inv.below i mem

end TraceRefinement
