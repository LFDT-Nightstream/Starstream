import RangeRows

open PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit
open ProtogaLattice.Protocols.Memory.MemoryTrace
open StarstreamCircuit RangeRows

namespace SavedPhase

set_option maxRecDepth 4096

def column := (circuit.column? "COL_CALL_FRAME_SAVED_PHASE").get!

-- Flag this proof for removal or revision if its exported obligation changes.
example : (circuit.families.find? (fun f => f.name == "COL_CALL_FRAME_SAVED_PHASE")).map
    (fun f => (f.count, f.width)) = some (1, .repairable 4) := by decide

private def named (s : String) := (circuit.column? s).get!
private def before := named "COL_CURR_PHASE_BEFORE"
private def afterPhase := named "COL_CURR_PHASE_AFTER"
private def push := named "COL_CALL_STACK_PUSH"
private def receiveHandle := named "COL_SEL_RECEIVE_NEW_RESOURCE_HANDLE"
private def receiveResult := named "COL_SEL_RECEIVE_CALL_RESULT"
private def resumeGate := named "COL_SEL_RESUME_EFFECT"
private def gates := [push, receiveHandle, receiveResult, resumeGate]

private theorem phase_bound (w : circuit.Assignment) (sat : circuit.Sat w)
    (s : String) (hs : s = "COL_CURR_PHASE_BEFORE" ∨ s = "COL_CURR_PHASE_AFTER") :
    (circuit.env w (named s)).val < 2^4 := by
  let terms := termsFor rows85 s (named s)
  apply bounded w sat _ 4 terms
  · apply fromChunk _ rfl 85 (chunk := rows85) rfl
    rcases hs with rfl | rfl <;> decide
  · have h : ∀ t ∈ terms, bitRow t.1 ∈ rows85.map TaggedRow.row := by
      rcases hs with rfl | rfl <;> decide
    exact fun t ht => fromChunk _ rfl 85 rfl (h t ht)
  · rcases hs with rfl | rfl <;> decide

private def copyRow (g a b : Nat) : Row Params.v1Modulus :=
  ⟨varLC g, lc [(a, 1), (b, -1)], lc [], 0⟩

private theorem gate_zero (w : circuit.Assignment) (sat : circuit.Sat w) (g a b : Nat)
    (h : copyRow g a b ∈ rows) (neq : circuit.env w a ≠ circuit.env w b) :
    circuit.env w g = 0 := by
  have eq := sat.2 _ h
  simp [Row.holds_bilinear, copyRow, lc, varLC, Lin.eval, ← sub_eq_add_neg] at eq
  let : Fact (Nat.Prime Params.v1Modulus) := ⟨Params.v1_prime⟩
  have cancel (x y z : ZMod Params.v1Modulus) (h : x * (y - z) = 0) (hne : y ≠ z) :
      x = 0 := by simpa [mul_eq_zero, sub_eq_zero, hne] using h
  exact cancel _ _ _ eq neq

private theorem gates_off (w : circuit.Assignment) (sat : circuit.Sat w)
    (large : ¬ (circuit.env w column).val < 2^4) : ∀ g ∈ gates, circuit.env w g = 0 := by
  have hb := phase_bound w sat _ (Or.inl rfl)
  have ha := phase_bound w sat _ (Or.inr rfl)
  have hb' : circuit.env w column ≠ circuit.env w before := fun h => large (h.symm ▸ hb)
  have ha' : circuit.env w afterPhase ≠ circuit.env w column := fun h => large (h ▸ ha)
  intro g hg
  simp only [gates, List.mem_cons, List.not_mem_nil, or_false] at hg
  rcases hg with rfl | rfl | rfl | rfl
  · exact gate_zero w sat _ _ _ (fromChunk _ rfl 5 (chunk := rows5) rfl (by decide)) hb'
  · exact gate_zero w sat _ _ _ (fromChunk _ rfl 2 (chunk := rows2) rfl (by decide)) ha'
  · exact gate_zero w sat _ _ _ (fromChunk _ rfl 3 (chunk := rows3) rfl (by decide)) ha'
  · exact gate_zero w sat _ _ _ (fromChunk _ rfl 3 (chunk := rows3) rfl (by decide)) ha'

private def clear (w : circuit.Assignment) : circuit.Assignment :=
  fun i => if i.val = column then 0 else w i

private theorem untouched (w : circuit.Assignment) {i : Nat} (h : i ≠ column) :
    circuit.env (clear w) i = circuit.env w i := by simp [Description.env, clear, h]

private def avoids (l : Lin Params.v1Modulus) := l.terms.all fun t => t.1 != column

private theorem eval_same (w : circuit.Assignment) (l : Lin Params.v1Modulus) (h : avoids l) :
    l.eval (circuit.env (clear w)) = l.eval (circuit.env w) := by
  unfold Lin.eval
  congr 2
  apply List.map_congr_left
  intro t ht
  rw [untouched w (i := t.1) (by simpa using List.all_eq_true.mp h t ht)]

-- Every exported row is a product `a * b = c`. It either omits the column entirely or becomes
-- 0 * b = 0 when the four phase-copy gates are off. Inspect every row of the exported circuit.
private def safeRow (r : Row Params.v1Modulus) : Bool :=
  r.s == 0 &&
  ((avoids r.a && avoids r.b && avoids r.c) ||
    (gates.any (fun g => r.a == varLC g) && r.c == lc []))

private theorem checkChunks (chunks : List (List TaggedRow)) (h : chunks.flatten = circuit.constraints)
    (checked : ∀ ch ∈ chunks, ch.all (fun t => safeRow t.row) = true) :
    ∀ t ∈ circuit.constraints, safeRow t.row = true := by
  rintro t ht
  rw [← h] at ht
  obtain ⟨ch, hc, ht⟩ := List.mem_flatten.mp ht
  exact List.all_eq_true.mp (checked ch hc) t ht

set_option maxHeartbeats 4000000 in
set_option maxRecDepth 4096 in
private theorem row_inventory : ∀ t ∈ circuit.constraints, safeRow t.row = true := by
  apply checkChunks _ rfl
  simp only [List.forall_mem_cons]
  repeat' apply And.intro
  all_goals decide

private theorem cleared_sat (w : circuit.Assignment) (sat : circuit.Sat w)
    (off : ∀ g ∈ gates, circuit.env w g = 0) : circuit.Sat (clear w) := by
  constructor
  · exact (untouched w (i := circuit.oneColumn) (by decide)).trans sat.1
  · intro r hr
    obtain ⟨t, ht, rfl⟩ := List.mem_map.mp hr
    have safe := row_inventory t ht
    have holds := sat.2 _ (List.mem_map_of_mem ht)
    generalize t.row = r at safe holds ⊢
    obtain ⟨ra, rb, rc, rs⟩ := r
    simp only [safeRow, Bool.or_eq_true, Bool.and_eq_true, List.any_eq_true, beq_iff_eq] at safe
    obtain ⟨rfl, safe⟩ := safe
    rw [Row.holds_bilinear] at holds ⊢
    rcases safe with ⟨⟨a, b⟩, c⟩ | ⟨⟨g, hg, ha⟩, hc⟩
    · rw [eval_same w _ a, eval_same w _ b, eval_same w _ c]
      exact holds
    · have distinct : ∀ i ∈ gates, i ≠ column := by decide
      simp [ha, hc, varLC, lc, Lin.eval, untouched w (distinct g hg), off g hg]

private def activationColumns : Activation → List Nat
  | .always => []
  | .when c | .«unless» c => [c]

private def priorColumns : PortKind → List Nat
  | .read => []
  | .write prior => prior.toList

private def inputs (p : PortSpec) :=
  activationColumns p.activation ++ p.addressColumns ++ [p.valueColumn] ++ priorColumns p.portKind

private def safePort (p : PortSpec) : Bool :=
  !(inputs p).contains column || match p.activation with
    | .when g => gates.contains g
    | _ => false

private theorem port_same (w : circuit.Assignment) (off : ∀ g ∈ gates, circuit.env w g = 0)
    (m : Nat) (p : PortSpec) (safe : safePort p = true) :
    portEvent m (circuit.memoryWitness (clear w)) p = portEvent m (circuit.memoryWitness w) p := by
  have same (i : Nat) (h : i ≠ column) :
      circuit.memoryWitness (clear w) i = circuit.memoryWitness w i := by
    change ((circuit.env (clear w) i).val : Int) = _
    rw [untouched w h]
    rfl
  simp only [safePort, Bool.or_eq_true, Bool.not_eq_true'] at safe
  rcases safe with free | disabled
  · have absent : column ∉ inputs p := by simpa using free
    have eq (i : Nat) (hi : i ∈ inputs p) := same i (fun h => absent (h ▸ hi))
    have act : active (circuit.memoryWitness (clear w)) p.activation =
        active (circuit.memoryWitness w) p.activation := by
      cases h : p.activation with
      | always => rfl
      | when c | «unless» c => simp [active, eq c (by simp [inputs, h, activationColumns])]
    have address := List.map_congr_left (l := p.addressColumns)
      (fun i hi => eq i (by simp [inputs, hi]))
    have value := eq p.valueColumn (by simp [inputs])
    simp only [portEvent, act, address, value]
    cases h : p.portKind with
    | read => rfl
    | write prior =>
      cases hp : prior with
      | none => rfl
      | some i => simp [eq i (by simp [inputs, h, hp, priorColumns])]
  · cases h : p.activation with
    | always | «unless» => simp [h] at disabled
    | when g =>
      have hg : g ∈ gates := by simpa [h] using disabled
      have distinct : ∀ i ∈ gates, i ≠ column := by decide
      have zero : circuit.memoryWitness w g = 0 := by
        change ((circuit.env w g).val : Int) = 0
        rw [off g hg]
        rfl
      simp [portEvent, h, active, same g (distinct g hg), zero]

private theorem events_same (w : circuit.Assignment) (off : ∀ g ∈ gates, circuit.env w g = 0) :
    circuit.events (clear w) = circuit.events w := by
  have ports : ∀ m ∈ circuit.catalog, ∀ p ∈ m.ports, safePort p = true := by decide
  unfold Description.events eventsForRow
  simp only [List.flatMap_def]
  congr 1
  apply List.map_congr_left
  intro m hm
  congr 1
  apply List.map_congr_left
  intro p hp
  rw [port_same w off _ _ (ports m hm p hp)]

/-- When a phase is saved or restored it already fits in four bits. Otherwise
zeroing this one advice column preserves the entire observed step. -/
theorem repairable (w : circuit.Assignment) (sat : circuit.Sat w) :
    circuit.Repairable w column 4 := by
  by_cases small : (circuit.env w column).val < 2^4
  · exact ⟨w, sat, small, rfl, rfl, rfl, rfl, fun _ _ => rfl⟩
  have off := gates_off w sat small
  refine ⟨clear w, cleared_sat w sat off, ?_, events_same w off, ?_, ?_, ?_, ?_⟩
  · simp [Description.env, clear]
  · have free : ∀ i ∈ List.range circuit.publicCount, i ≠ column := by decide
    exact List.map_congr_left fun i hi => untouched w (free i hi)
  · have free : ∀ l ∈ circuit.continuity.flatMap ContinuityGroup.links, l.2 ≠ column := by decide
    exact List.map_congr_left fun l hl => untouched w (free l hl)
  · have free : ∀ l ∈ circuit.continuity.flatMap ContinuityGroup.links, l.1 ≠ column := by decide
    exact List.map_congr_left fun l hl => untouched w (free l hl)
  · intro i hi
    simp [clear, hi]

end SavedPhase
