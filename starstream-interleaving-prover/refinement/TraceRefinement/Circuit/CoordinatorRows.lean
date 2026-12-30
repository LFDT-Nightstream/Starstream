import TraceRefinement.Circuit.ResourceRows

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows ResourceRows
open ProtogaLattice ProtogaLattice.Exec.Circuit

namespace CoordinatorRows

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

def kind (w : circuit.Assignment) (i : Nat) : Int :=
  word w (column "COL_CALL_RESOURCE_KINDS") / 4 ^ i % 4

private def terms : List (Nat × F) := [(kindBit 0 0,1),(kindBit 0 1,2),(kindBit 1 0,4),(kindBit 1 1,8),
  (kindBit 2 0,16),(kindBit 2 1,32),(kindBit 3 0,64),(kindBit 3 1,128)]

private theorem bits {w} (sat : circuit.Sat w) (i : Fin resourceSlots) (n : Fin 2) :
    circuit.env w (kindBit i n) = 0 ∨ circuit.env w (kindBit i n) = 1 :=
  bit_of_row w sat _ (fromChunk _ rfl 43 (chunk := rows43) rfl (by fin_cases i <;> fin_cases n <;> decide))

private theorem digit (a b c d : Int) (ha : 0 ≤ a ∧ a < 4) (hb : 0 ≤ b ∧ b < 4)
    (hc : 0 ≤ c ∧ c < 4) (hd : 0 ≤ d ∧ d < 4) (i : Fin resourceSlots) :
    (a + 4*b + 16*c + 64*d) / 4 ^ i.val % 4 = [a,b,c,d][i.val]! := by
  fin_cases i
  · change _ / 1 % 4 = a; omega
  · change _ / 4 % 4 = b; omega
  · change _ / 16 % 4 = c; omega
  · change _ / 64 % 4 = d; omega

/-- Each two-bit digit in the event is exactly the pair used by the handoff rows. -/
private theorem kindEq {w} (sat : circuit.Sat w) (i : Fin resourceSlots) :
    kind w i = word w (kindBit i 0) + 2 * word w (kindBit i 1) := by
  have packed := sat.2 _ (fromChunk _ rfl 43 (chunk := rows43) rfl
    (by decide : (⟨lc terms, varLC one, varLC (column "COL_CALL_RESOURCE_KINDS"), 0⟩ :
      Row Params.v1Modulus) ∈ rows43.map TaggedRow.row))
  simp [Row.holds_bilinear, lc, varLC, Lin.eval, show circuit.env w one = 1 from sat.1] at packed
  have bt (t) (ht : t ∈ terms) := bit_of_row w sat t.1
    (fromChunk _ rfl 43 rfl ((by decide : ∀ t ∈ terms, bitRow t.1 ∈ rows43.map TaggedRow.row) t ht))
  have eq := bitSum (circuit.env w) terms bt (by decide)
  rw [packed] at eq
  let pair (j : Fin resourceSlots) := word w (kindBit j 0) + 2 * word w (kindBit j 1)
  have small (j : Fin resourceSlots) : 0 ≤ pair j ∧ pair j < 4 := by
    have bound (n : Fin 2) : word w (kindBit j n) ≤ 1 := by
      unfold word
      rcases bits sat j n with h | h <;> rw [h] <;> decide
    have lo : word w (kindBit j 0) ≤ 1 := bound 0
    have hi : word w (kindBit j 1) ≤ 1 := bound 1
    unfold pair; unfold word at lo hi ⊢
    omega
  have sum : word w (column "COL_CALL_RESOURCE_KINDS") = pair 0 + 4 * pair 1 + 16 * pair 2 + 64 * pair 3 := by
    simp only [terms, List.map_cons, List.map_nil, List.sum_cons, List.sum_nil,
      show (1 : F).val = 1 by rfl,
      show (2 : F).val = 2 by rfl,
      show (4 : F).val = 4 by rfl,
      show (8 : F).val = 8 by rfl,
      show (16 : F).val = 16 by rfl,
      show (32 : F).val = 32 by rfl,
      show (64 : F).val = 64 by rfl,
      show (128 : F).val = 128 by rfl] at eq
    unfold pair; unfold word
    omega
  unfold kind
  rw [sum, digit _ _ _ _ (small 0) (small 1) (small 2) (small 3) i]
  fin_cases i <;> rfl

theorem handleBound {w} (sat : circuit.Sat w) (i : Fin resourceSlots) :
    0 ≤ word w (column "COL_CALL_HANDLE" i) ∧ word w (column "COL_CALL_HANDLE" i) < 2^32 := by
  have mem {r : Row Params.v1Modulus} (h : r ∈ (rows43 ++ rows44 ++ rows45).map TaggedRow.row) :
      r ∈ rows := by
    simp only [List.map_append, List.mem_append] at h
    rcases h with (h | h) | h
    · exact fromChunk _ rfl 43 rfl h
    · exact fromChunk _ rfl 44 rfl h
    · exact fromChunk _ rfl 45 rfl h
  let ts := termsFor (rows43 ++ rows44 ++ rows45) "COL_CALL_HANDLE" (column "COL_CALL_HANDLE" i)
  have bt : ∀ t ∈ ts, bitRow t.1 ∈ (rows43 ++ rows44 ++ rows45).map TaggedRow.row := by
    fin_cases i <;> decide
  have h := bounded w sat (column "COL_CALL_HANDLE" i) 32 ts (mem (by fin_cases i <;> decide))
    (fun t ht => mem (bt t ht)) (by fin_cases i <;> decide)
  unfold word
  omega

private def active (i : Fin resourceSlots) := lc [(kindBit i 0,1),(kindBit i 1,1)]
private def inactive (i : Fin resourceSlots) : Lin Params.v1Modulus := ⟨1, [(kindBit i 0,-1),(kindBit i 1,-1)]⟩

private theorem digitCases {op w} (which : op = .callCoordinator ∨ op = .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) (i : Fin resourceSlots) :
    (kind w i = 0 ∧ circuit.env w (kindBit i 0) = 0 ∧ circuit.env w (kindBit i 1) = 0) ∨
    ((kind w i = 1 ∨ kind w i = 2) ∧ (active i).eval (circuit.env w) = 1) := by
  have excl : (⟨varLC (kindBit i 0), varLC (kindBit i 1), k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with rfl | rfl <;> fin_cases i <;> exact exported sel sat 4 rows4
  have low : circuit.env w (kindBit i 0) = 0 ∨ circuit.env w (kindBit i 0) = 1 := bits sat i 0
  have high : circuit.env w (kindBit i 1) = 0 ∨ circuit.env w (kindBit i 1) = 1 := bits sat i 1
  rw [kindEq sat]
  unfold word
  simp [Row.holds_bilinear, varLC, lc, Lin.eval, k] at excl
  simp only [active, lc, Lin.eval, List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]
  rcases low with l | l <;> rcases high with h | h <;> rw [l, h] at excl ⊢ <;>
    first | decide | exact absurd excl (by decide)

theorem kindRange {op w} (which : op = .callCoordinator ∨ op = .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) (i : Fin resourceSlots) :
    0 ≤ kind w i ∧ kind w i ≤ 2 := by
  rcases digitCases which sel sat i with ⟨h, _⟩ | ⟨h | h, _⟩ <;> rw [h] <;> decide

/-- Active arguments form a prefix. -/
theorem previousUsed {op w} (which : op = .callCoordinator ∨ op = .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) (i : Fin resourceSlots)
    (pos : i.val ≠ 0) (used : kind w i ≠ 0) : kind w (i.val - 1) ≠ 0 := by
  let prev : Fin resourceSlots := ⟨i.val - 1, by omega⟩
  have gate : (⟨active i, inactive prev, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with rfl | rfl <;> fin_cases i <;> first | exact absurd rfl pos | exact exported sel sat 4 rows4
  obtain ⟨_, on⟩ := (digitCases which sel sat i).resolve_left (fun h => used h.1)
  intro zero
  have z : kind w prev = 0 := zero
  obtain ⟨_, lo, hi⟩ := (digitCases which sel sat prev).resolve_right (by rintro ⟨h, _⟩; omega)
  rw [Row.holds_bilinear, on] at gate
  simp [inactive, Lin.eval, k, lo, hi] at gate
  exact absurd gate (by decide)

/-- Unused arguments have a zero handle and no ID to pass to the callee. -/
theorem unused {op w} (which : op = .callCoordinator ∨ op = .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) (i : Fin resourceSlots)
    (zero : kind w i = 0) :
    word w (column "COL_CALL_HANDLE" i) = 0 ∧ word w (resourceId i) = 0 := by
  obtain ⟨_, lo, hi⟩ := (digitCases which sel sat i).resolve_right (by rintro ⟨h, _⟩; omega)
  have clear (c : Nat) (h : (⟨inactive i, varLC c, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
      word w c = 0 := by
    have eq : circuit.env w c = 0 := by
      simpa [Row.holds_bilinear, inactive, varLC, lc, Lin.eval, k, lo, hi] using h
    unfold word; rw [eq]; rfl
  constructor <;> apply clear <;> rcases which with rfl | rfl <;> fin_cases i <;> exact exported sel sat 4 rows4

private theorem activeTag {op w} (which : op = .callCoordinator ∨ op = .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) (i : Fin resourceSlots)
    (combined : circuit.env w (column "COL_CALL_HANDLE_READ" i) + circuit.env w (argumentWrite i) = 1) :
    ∃ q : Nat, word w (resourceId i) = kind w i + 4 * q := by
  let read := column "COL_CALL_HANDLE_READ" i
  change circuit.env w read + _ = 1 at combined
  have same (n : Fin 2) : circuit.env w (tag i n) = circuit.env w (kindBit i n) := by
    have gate : (⟨lc [(read,1),(argumentWrite i,1)], lc [(tag i n,1),(kindBit i n,-1)], k 0, 0⟩ :
        Row Params.v1Modulus).Holds (circuit.env w) := by
      rcases which with rfl | rfl <;> fin_cases i <;> fin_cases n <;> exact exported sel sat 4 rows4
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, lc, Lin.eval, k, combined, sub_eq_add_neg] using gate
  obtain ⟨q, eq⟩ := resourceTag sat i
  refine ⟨q, ?_⟩
  rw [kindEq sat]
  unfold word
  have lo : circuit.env w (tag i 0) = circuit.env w (kindBit i 0) := same 0
  have hi : circuit.env w (tag i 1) = circuit.env w (kindBit i 1) := same 1
  rw [lo, hi] at eq
  omega

/-- A used handle enables a resolver read and its kind must match the resolved ID. -/
theorem usedArgument {w} (sel : Selected .callCoordinator w) (sat : circuit.Sat w) (i : Fin resourceSlots)
    (used : kind w i ≠ 0) :
    circuit.memoryWitness w (column "COL_CALL_HANDLE_READ" i) = 1 ∧
    ∃ q : Nat, word w (resourceId i) = kind w i + 4 * q := by
  let read := column "COL_CALL_HANDLE_READ" i
  obtain ⟨_, on⟩ := (digitCases (Or.inl rfl) sel sat i).resolve_left (fun h => used h.1)
  have rd : (⟨active i, k 1, varLC read, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    fin_cases i <;> exact exported sel sat 4 rows4
  have wr : (⟨active i, k 0, varLC (argumentWrite i), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    fin_cases i <;> exact exported sel sat 4 rows4
  rw [Row.holds_bilinear, on] at rd wr
  have enabled : circuit.env w read = 1 := by
    symm; simpa [Lin.eval, varLC, lc, k] using rd
  have disabled : circuit.env w (argumentWrite i) = 0 := by
    symm; simpa [Lin.eval, varLC, lc, k] using wr
  refine ⟨?_, activeTag (Or.inl rfl) sel sat i ?_⟩
  · change ((circuit.env w read).val : Int) = 1
    rw [enabled]; rfl
  · change circuit.env w read + _ = 1
    rw [enabled, disabled, add_zero]

/-- Entry enables precisely the writes of the supplied resource kinds. -/
theorem entrySlot {w} (sel : Selected .enterCall w) (sat : circuit.Sat w) (i : Fin resourceSlots) :
    word w (resourceId i) = word w (column "COL_PENDING_RESOURCES_BEFORE" i) ∧
    ((kind w i = 0 ∧ word w (resourceId i) = 0 ∧ circuit.memoryWitness w (argumentWrite i) = 0) ∨
     ((kind w i = 1 ∨ kind w i = 2) ∧ circuit.memoryWitness w (argumentWrite i) = 1 ∧
       ∃ q : Nat, word w (resourceId i) = kind w i + 4 * q)) := by
  refine ⟨?_, ?_⟩
  · apply wordEq
    fin_cases i <;> first | exact exported sel sat 4 rows4 | exact exported sel sat 5 rows5
  have wr : (⟨active i, k 1, varLC (argumentWrite i), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    fin_cases i <;> exact exported sel sat 4 rows4
  rcases digitCases (Or.inr rfl) sel sat i with ⟨zero, lo, hi⟩ | ⟨kind, on⟩
  · have off : circuit.env w (argumentWrite i) = 0 := by
      symm; simpa [Row.holds_bilinear, active, lc, Lin.eval, k, varLC, lo, hi] using wr
    refine Or.inl ⟨zero, (unused (Or.inr rfl) sel sat i zero).2, ?_⟩
    change ((circuit.env w (argumentWrite i)).val : Int) = 0
    rw [off]; rfl
  · let read := column "COL_CALL_HANDLE_READ" i
    have rd : (⟨active i, k 0, varLC read, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
      fin_cases i <;> exact exported sel sat 4 rows4
    rw [Row.holds_bilinear, on] at rd wr
    have enabled : circuit.env w (argumentWrite i) = 1 := by
      symm; simpa [Lin.eval, varLC, lc, k] using wr
    have disabled : circuit.env w read = 0 := by
      symm; simpa [Lin.eval, varLC, lc, k] using rd
    refine Or.inr ⟨kind, ?_, activeTag (Or.inr rfl) sel sat i ?_⟩
    · change ((circuit.env w (argumentWrite i)).val : Int) = 1
      rw [enabled]; rfl
    · change circuit.env w read + _ = 1
      rw [disabled, enabled, zero_add]

theorem handoff {w} (sel : Selected .callCoordinator w) (sat : circuit.Sat w) (i : Fin resourceSlots) :
    word w (column "COL_PENDING_RESOURCES_AFTER" i) = word w (resourceId i) := by
  apply wordEq
  fin_cases i <;> first | exact exported sel sat 4 rows4 | exact exported sel sat 5 rows5

end CoordinatorRows
