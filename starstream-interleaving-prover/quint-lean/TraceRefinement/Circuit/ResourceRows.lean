import TraceRefinement.Circuit.ExecutionRows

/-! Instance depth, holder-local resolver accesses and token ownership. -/

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit

namespace ResourceRows

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

def instanceDepthBefore := column "COL_INSTANCE_DEPTH_BEFORE"
def instanceDepthAfter := column "COL_INSTANCE_DEPTH_AFTER"
def push := column "COL_INSTANCE_PUSH"
def pop := column "COL_INSTANCE_POP"
def bindHandle := column "COL_RESOURCE_RESOLVER_WRITE"
def holder := column "COL_RESOURCE_RESOLVER_ADDR_CID"
def handle := column "COL_RESOURCE_RESOLVER_ADDR_HANDLE"
def value := column "COL_RESOURCE_RESOLVER_VALUE"
def unbound := column "COL_UNBOUND_VALUE"
def argumentWrite (i : Nat) := column "COL_CALL_HANDLE_WRITE" i

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

/-- Calls that push onto the instance stack. -/
abbrev pushesInstance := scriptCall

theorem pushGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w push = if pushesInstance op then 1 else 0 := by
  let v : F := if pushesInstance op then 1 else 0
  have h : (⟨⟨v, [(push,-1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 3 rows3
  apply Eq.symm
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, v] using h

def pops (op : Opcode) := op = .receiveCallResult ∨ op = .receiveNewResourceHandle
instance (op : Opcode) : Decidable (pops op) := by unfold pops; infer_instance

theorem popGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w pop = if pops op then 1 else 0 := by
  have h : (⟨⟨-(if pops op then 1 else 0), [(pop,1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 3 rows3
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm] using h

/-- Opcodes that bind a handle through the primary resolver write port. -/
def binds (op : Opcode) := op = .receiveNewResourceHandle ∨ op = .upcast ∨ op = .enterAttach
instance (op : Opcode) : Decidable (binds op) := by unfold binds; infer_instance

theorem resolverGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w bindHandle = if binds op then 1 else 0 := by
  have h : (⟨⟨-(if binds op then 1 else 0), [(bindHandle,1)]⟩, k 1, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 1 rows1
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm] using h

def secondHandle := column "COL_RESOURCE_RESOLVER_SECOND_ADDR_HANDLE"
def secondValue := column "COL_RESOLVER_SECOND_VALUE"
def primaryRead := column "COL_RESOURCE_RESOLVER_READ"
def secondRead := column "COL_RESOLVER_SECOND_READ"

/-- Upcast reads its source here, and Attach reads the destination. -/
theorem secondReadOn {op w} (which : op = .upcast ∨ op = .attach) (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w secondRead = 1 := by
  have h : (⟨⟨-1, [(secondRead,1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with rfl | rfl <;> exact exported sel sat 1 rows1
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm] using h

/-- The current holder receives the same packed ID that the source read returns. -/
theorem upcastBinding {w} (sel : Selected .upcast w) (sat : circuit.Sat w) :
    word w holder = word w (column "COL_CURR_BEFORE") ∧ word w value = word w secondValue := by
  constructor <;> apply ExecutionRows.wordEq <;> exact exported sel sat 1 rows1

/-- The inverse constraint forces the source and result handles to differ. -/
theorem upcastDistinct {w} (sel : Selected .upcast w) (sat : circuit.Sat w) :
    word w secondHandle ≠ word w handle := by
  have h : (⟨lc [(handle,1),(secondHandle,-1)], varLC (column "COL_UPCAST_HANDLE_DIFF_INVERSE"),
      k 1, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  intro same
  have eq : circuit.env w secondHandle = circuit.env w handle := Fin.ext (Int.ofNat_inj.mp same)
  simp [Row.holds_bilinear, lc, Lin.eval, k, eq] at h
  exact (by decide : Params.v1Modulus ≠ 1) h

private def secondTerms := termsFor rows48 "COL_RESOLVER_SECOND_VALUE" secondValue
private def secondBit (i : Nat) := secondTerms[i]!.1

private theorem secondKind {w} (sat : circuit.Sat w) :
    (circuit.env w (secondBit 0) = 0 ∨ circuit.env w (secondBit 0) = 1) ∧
    (circuit.env w (secondBit 1) = 0 ∨ circuit.env w (secondBit 1) = 1) ∧
    ∃ q : Nat, (circuit.env w secondValue).val =
      (circuit.env w (secondBit 0)).val + 2 * (circuit.env w (secondBit 1)).val + 4 * q := by
  have bits (t) (ht : t ∈ secondTerms) := bit_of_row w sat t.1
    (fromChunk _ rfl 48 rfl ((by decide : ∀ t ∈ secondTerms, bitRow t.1 ∈ rows48.map TaggedRow.row) t ht))
  have mem : (⟨lc secondTerms, varLC one, varLC secondValue, 0⟩ : Row Params.v1Modulus) ∈
      rows48.map TaggedRow.row := by decide
  exact packedKind secondTerms bits (by decide) (by decide) (by decide) sat (sat.2 _ (fromChunk _ rfl 48 rfl mem))

/-- The source has exactly one kind bit set, so it cannot be the unbound sentinel. -/
theorem upcastBound {w} (sel : Selected .upcast w) (sat : circuit.Sat w) :
    word w secondValue ≠ 0 := by
  have h : (⟨k 1, ⟨-1, [(secondBit 0,1),(secondBit 1,1)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  obtain ⟨_, _, q, sum⟩ := secondKind sat
  intro zero
  unfold word at zero
  have lo : circuit.env w (secondBit 0) = 0 := Fin.ext (by change _ = 0; omega)
  have hi : circuit.env w (secondBit 1) = 0 := Fin.ext (by change _ = 0; omega)
  simp [Row.holds_bilinear, k, Lin.eval, lo, hi] at h
  exact (by decide : Params.v1Modulus ≠ 1) h

def callTarget := column "COL_CALL_TARGET"
private def targetTerms := termsFor rows73 "COL_CALL_TARGET" callTarget
private def targetBit (i : Nat) := targetTerms[i]!.1

/-- The first resolver read supplies the token that receives the turn. -/
theorem attachTarget {w} (sel : Selected .attach w) (sat : circuit.Sat w) :
    ∃ i : Int, word w callTarget = 4 * i + 2 := by
  have bits (t) (ht : t ∈ targetTerms) := bit_of_row w sat t.1 (by
    have mem : ∀ t ∈ targetTerms, bitRow t.1 ∈ rows72.map TaggedRow.row ∨ bitRow t.1 ∈ rows73.map TaggedRow.row := by decide
    rcases mem t ht with h | h
    · exact fromChunk _ rfl 72 rfl h
    · exact fromChunk _ rfl 73 rfl h)
  have mem : (⟨lc targetTerms, varLC one, varLC callTarget, 0⟩ : Row Params.v1Modulus) ∈ rows73.map TaggedRow.row := by decide
  obtain ⟨lo, hi, q, eq⟩ := packedKind (loBit := targetBit 0) (hiBit := targetBit 1) targetTerms bits
    (by decide) (by decide) (by decide) sat (sat.2 _ (fromChunk _ rfl 73 rfl mem))
  have gate : (⟨k 1, ⟨-2, [(targetBit 0,1),(targetBit 1,2)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 3 rows3
  simp [Row.holds_bilinear, Lin.eval, k] at gate
  refine ⟨q, ?_⟩
  unfold word
  rcases lo with l | l <;> rcases hi with h | h <;> rw [l, h] at gate eq <;>
    first | exact absurd gate (by decide) | (simp only [Fin.val_zero, show (1 : F).val = 1 by rfl] at eq; omega)

/-- The second resolver read supplies the UTXO that will own the token. -/
theorem attachOwner {w} (sel : Selected .attach w) (sat : circuit.Sat w) :
    ∃ i : Int, word w secondValue = 4 * i + 1 := by
  have gate : (⟨k 1, ⟨-1, [(secondBit 0,1),(secondBit 1,2)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 3 rows3
  obtain ⟨lo, hi, q, eq⟩ := secondKind sat
  simp [Row.holds_bilinear, Lin.eval, k] at gate
  refine ⟨q, ?_⟩
  unfold word
  rcases lo with l | l <;> rcases hi with h | h <;> rw [l, h] at gate eq <;>
    first | exact absurd gate (by decide) | (simp only [Fin.val_zero, show (1 : F).val = 1 by rfl] at eq; omega)

/-- Attach, HasMethod and CallMethod enable the primary resolver port for their target handle. -/
theorem primaryReadOn {op w} (which : op = .attach ∨ op = .hasMethod ∨ op = .callMethod) (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w primaryRead = 1 := by
  have h : (⟨⟨-1, [(primaryRead,1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with rfl | rfl | rfl <;> exact exported sel sat 1 rows1
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm] using h

/-- Both handles belong to the caller. The token becomes current and the callback receives the owner. -/
theorem attachBinding {w} (sel : Selected .attach w) (sat : circuit.Sat w) :
    word w holder = word w (column "COL_CURR_BEFORE") ∧ word w value = word w callTarget ∧
    word w (column "COL_PENDING_VALUE_AFTER") = word w secondValue := by
  refine ⟨wordEq _ _ (exported sel sat 3 rows3), wordEq _ _ (exported sel sat 3 rows3),
    Eq.trans (b := word w (column "COL_ARGUMENT_ROOT")) ?_ (wordEq _ _ (exported sel sat 3 rows3))⟩
  apply wordEq
  exact exported sel sat 3 rows3

/-- The token receives a local handle for the owner supplied by Attach. -/
theorem enterAttachBinding {w} (sel : Selected .enterAttach w) (sat : circuit.Sat w) :
    word w holder = word w (column "COL_CURR_BEFORE") ∧
    word w value = word w (column "COL_PENDING_VALUE_BEFORE") ∧
    word w (column "COL_EVENT_OWNER") = word w (column "COL_CURR_BEFORE") :=
  ⟨wordEq _ _ (exported sel sat 3 rows3), wordEq _ _ (exported sel sat 3 rows3),
    wordEq _ _ (exported sel sat 1 rows1)⟩

theorem unboundZero {w} (sat : circuit.Sat w) : word w unbound = 0 := by
  have h := sat.2 _ (fromChunk _ rfl 0 (chunk := rows0) rfl
    (by decide : (⟨varLC unbound, varLC one, k 0, 0⟩ : Row Params.v1Modulus) ∈ rows0.map TaggedRow.row))
  have eq : circuit.env w unbound = 0 := by
    simpa [Row.holds_bilinear, varLC, lc, Lin.eval, k, show circuit.env w one = 1 from sat.1] using h
  unfold word; rw [eq]; rfl

/-- A method call forwards no resource IDs. -/
theorem methodResources {w} (sel : Selected .callMethod w) (sat : circuit.Sat w) (i : Fin 4) :
    word w (column "COL_PENDING_RESOURCES_AFTER" i) = 0 := by
  have empty : circuit.env w (column "COL_PENDING_RESOURCES_AFTER" i) = 0 := by
    apply zeroValue
    fin_cases i <;> first | exact exported sel sat 4 rows4 | exact exported sel sat 5 rows5
  unfold word; rw [empty]; rfl

def resourceId (i : Fin 4) := column "COL_CALL_RESOURCE_ID" i
private def idTerms (i : Fin 4) :=
  termsFor (rows45 ++ rows46 ++ rows47) "COL_CALL_RESOURCE_ID" (resourceId i)
def tag (i : Fin 4) (n : Nat) := (idTerms i)[n]!.1

theorem resourceTag {w} (sat : circuit.Sat w) (i : Fin 4) :
    ∃ q : Nat, (circuit.env w (resourceId i)).val =
      (circuit.env w (tag i 0)).val + 2 * (circuit.env w (tag i 1)).val + 4 * q := by
  have mem {r : Row Params.v1Modulus} (h : r ∈ (rows45 ++ rows46 ++ rows47).map TaggedRow.row) :
      r ∈ rows := by
    simp only [List.map_append, List.mem_append] at h
    rcases h with (h | h) | h
    · exact fromChunk _ rfl 45 rfl h
    · exact fromChunk _ rfl 46 rfl h
    · exact fromChunk _ rfl 47 rfl h
  have bits : ∀ t ∈ idTerms i, bitRow t.1 ∈ (rows45 ++ rows46 ++ rows47).map TaggedRow.row := by
    fin_cases i <;> decide
  obtain ⟨_, _, q, sum⟩ := packedKind (c := resourceId i) (loBit := tag i 0) (hiBit := tag i 1)
    (idTerms i) (fun t ht => bit_of_row w sat t.1 (mem (bits t ht)))
    (by fin_cases i <;> decide) (by fin_cases i <;> decide) (by fin_cases i <;> decide)
    sat (sat.2 _ (mem (by fin_cases i <;> decide)))
  exact ⟨q, sum⟩

private theorem zeroTags {w} (sat : circuit.Sat w) (i : Fin 4) (zero : word w (resourceId i) = 0) :
    circuit.env w (tag i 0) = 0 ∧ circuit.env w (tag i 1) = 0 := by
  obtain ⟨q, sum⟩ := resourceTag sat i
  unfold word at zero
  constructor <;> apply Fin.ext <;> change _ = 0 <;> omega

def kindBit (i : Fin 4) (n : Nat) :=
  (termsFor rows43 "COL_CALL_RESOURCE_KINDS" (column "COL_CALL_RESOURCE_KINDS"))[2*i.val+n]!.1

/-- A write would force the kind bits to match the zero ID, disabling the write. -/
private theorem emptyArgument {w} (sel : Selected .enterCall w) (sat : circuit.Sat w) (i : Fin 4)
    (empty : word w (column "COL_PENDING_RESOURCES_BEFORE" i) = 0) :
    circuit.env w (argumentWrite i) = 0 := by
  have transfer : word w (resourceId i) = word w (column "COL_PENDING_RESOURCES_BEFORE" i) := by
    apply wordEq
    fin_cases i <;> first | exact exported sel sat 4 rows4 | exact exported sel sat 5 rows5
  obtain ⟨lo, hi⟩ := zeroTags sat i (transfer.trans empty)
  let read := column "COL_CALL_HANDLE_READ" i
  let active := lc [(kindBit i 0,1),(kindBit i 1,1)]
  have rd : (⟨active, k 0, varLC read, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    fin_cases i <;> exact exported sel sat 4 rows4
  have wr : (⟨active, k 1, varLC (argumentWrite i), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    fin_cases i <;> exact exported sel sat 4 rows4
  have off : circuit.env w read = 0 := by
    symm; simpa [Row.holds_bilinear, k, varLC, Lin.eval, lc] using rd
  by_contra on
  have same (n : Fin 2) : circuit.env w (kindBit i n) = circuit.env w (tag i n) := by
    have gate : (⟨lc [(read,1),(argumentWrite i,1)], lc [(tag i n,1),(kindBit i n,-1)], k 0, 0⟩ :
        Row Params.v1Modulus).Holds (circuit.env w) := by
      fin_cases i <;> fin_cases n <;> exact exported sel sat 4 rows4
    symm
    apply sub_eq_zero.mp
    apply scaledZero on
    simpa [Row.holds_bilinear, lc, Lin.eval, k, off, sub_eq_add_neg] using gate
  apply on
  symm
  have low : circuit.env w (kindBit i 0) = 0 := (same 0).trans lo
  have high : circuit.env w (kindBit i 1) = 0 := (same 1).trans hi
  simpa [Row.holds_bilinear, active, lc, Lin.eval, k, varLC, low, high] using wr

def NoArguments (op : Opcode) (w : circuit.Assignment) : Prop :=
  op = .enterCall → ∀ i : Fin 4, word w (column "COL_PENDING_RESOURCES_BEFORE" i) = 0

/-- With the argument port disabled, the two mutually exclusive bits and the handle
are all zero. This also checks the resource operands observed in the event. -/
private theorem emptyLane {w} (sel : Selected .enterCall w) (sat : circuit.Sat w)
    (empty : NoArguments .enterCall w) (i : Fin 4) :
    circuit.env w (kindBit i 0) = 0 ∧ circuit.env w (kindBit i 1) = 0 ∧
    word w (column "COL_CALL_HANDLE" i) = 0 := by
  let lo := kindBit i 0
  let hi := kindBit i 1
  have excl : (⟨varLC lo, varLC hi, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    fin_cases i <;> exact exported sel sat 4 rows4
  have wr : (⟨lc [(lo,1),(hi,1)], k 1, varLC (argumentWrite i), 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    fin_cases i <;> exact exported sel sat 4 rows4
  have dest : (⟨⟨1, [(lo,-1),(hi,-1)]⟩, varLC (column "COL_CALL_HANDLE" i), k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := by
    fin_cases i <;> exact exported sel sat 4 rows4
  simp [Row.holds_bilinear, varLC, lc, Lin.eval, k, emptyArgument sel sat i (empty rfl i)] at wr
  have low : circuit.env w lo = 0 := by
    by_contra h
    have high := scaledZero (x := circuit.env w hi) h (by
      simpa [Row.holds_bilinear, varLC, lc, Lin.eval, k] using excl)
    exact h (by simpa [high] using wr)
  have high : circuit.env w hi = 0 := by simpa [low] using wr
  have handle : circuit.env w (column "COL_CALL_HANDLE" i) = 0 := by
    simpa [Row.holds_bilinear, varLC, lc, Lin.eval, k, low, high] using dest
  exact ⟨low, high, by unfold word; rw [handle]; rfl⟩

theorem methodOperands {w} (sel : Selected .enterCall w) (sat : circuit.Sat w)
    (empty : NoArguments .enterCall w) :
    word w (column "COL_CALL_RESOURCE_KINDS") = 0 ∧
    ∀ i : Fin 4, word w (column "COL_CALL_HANDLE" i) = 0 := by
  have lane := emptyLane sel sat empty
  refine ⟨?_, fun i => (lane i).2.2⟩
  have packed : (⟨lc [(kindBit 0 0,1),(kindBit 0 1,2),(kindBit 1 0,4),(kindBit 1 1,8),
      (kindBit 2 0,16),(kindBit 2 1,32),(kindBit 3 0,64),(kindBit 3 1,128)],
      k 1, varLC (column "COL_CALL_RESOURCE_KINDS"), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 43 rows43
  have zero : circuit.env w (column "COL_CALL_RESOURCE_KINDS") = 0 := by
    symm
    simpa [Row.holds_bilinear, varLC, lc, Lin.eval, k, (lane 0).1, (lane 0).2.1,
      (lane 1).1, (lane 1).2.1, (lane 2).1, (lane 2).2.1, (lane 3).1, (lane 3).2.1] using packed
  unfold word; rw [zero]; rfl

/-- Only EnterCall with resource arguments can write through the argument ports. -/
theorem argumentOff {op w} (empty : NoArguments op w) (sel : Selected op w) (sat : circuit.Sat w) (i : Fin 4) :
    circuit.memoryWitness w (argumentWrite i) = 0 := by
  change ((circuit.env w (argumentWrite i)).val : Int) = 0
  by_cases entry : op = .enterCall
  · subst op; rw [emptyArgument sel sat i (empty rfl i)]; rfl
  let active := lc [(kindBit i 0,1),(kindBit i 1,1)]
  let enter := column "COL_SEL_ENTER_CALL"
  have h : (⟨active, varLC enter, varLC (argumentWrite i), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    apply sat.2
    apply fromChunk _ rfl 4 (chunk := rows4) rfl
    fin_cases i <;> decide
  have off : circuit.env w enter = 0 := by
    rw [sel enter (by decide)]; cases op <;> first | exact absurd rfl entry | decide
  have eq : circuit.env w (argumentWrite i) = 0 := by
    symm; simpa [Row.holds_bilinear, varLC, lc, Lin.eval, off] using h
  rw [eq]; rfl

/-- Both depth registers are range checked. This excludes popping the entry coordinator
(depth zero) as well as wrapping on a push. -/
theorem depth {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    word w instanceDepthAfter = word w instanceDepthBefore + (if pushesInstance op then 1 else 0) - (if pops op then 1 else 0) := by
  have h := sat.2 _ (fromChunk _ rfl 3 (chunk := rows3) rfl
    (by decide : (⟨lc [(instanceDepthAfter,1),(instanceDepthBefore,-1),(push,-1),(pop,1)], varLC one, k 0, 0⟩ :
      Row Params.v1Modulus) ∈ rows3.map TaggedRow.row))
  have eq : circuit.env w instanceDepthAfter + circuit.env w pop = circuit.env w instanceDepthBefore + circuit.env w push := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, Lin.eval, k, lc, varLC, show circuit.env w one = 1 from sat.1, sub_eq_add_neg, add_comm, add_assoc,
      add_left_comm] using h
  have b : (circuit.env w instanceDepthBefore).val < 2^32 := by
    let ts := termsFor rows52 "COL_INSTANCE_DEPTH_BEFORE" instanceDepthBefore
    apply bounded w sat instanceDepthBefore 32 ts (fromChunk _ rfl 52 (chunk := rows52) rfl (by decide))
    · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows52.map TaggedRow.row := by decide
      exact fun t ht => fromChunk _ rfl 52 rfl (bits t ht)
    · decide
  have a : (circuit.env w instanceDepthAfter).val < 2^32 := by
    let ts := termsFor rows53 "COL_INSTANCE_DEPTH_AFTER" instanceDepthAfter
    apply bounded w sat instanceDepthAfter 32 ts (fromChunk _ rfl 53 (chunk := rows53) rfl (by decide))
    · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows52.map TaggedRow.row ∨ bitRow t.1 ∈ rows53.map TaggedRow.row := by decide
      intro t ht
      rcases bits t ht with h | h
      · exact fromChunk _ rfl 52 rfl h
      · exact fromChunk _ rfl 53 rfl h
    · decide
  rw [pushGate sel sat, popGate sel sat] at eq
  have vals := congrArg Fin.val eq
  unfold word
  split_ifs at * <;> simp only [Fin.val_add, Fin.val_zero, show (1 : F).val = 1 by rfl,
    Params.v1Modulus] at vals <;> omega

def tokenTypeWrite := column "COL_TOKEN_TYPE_ID_WRITE"
def tokenTypeId := column "COL_TOKEN_TYPE_ID"

/-- Storage loads are inactive during execution. Only mint entry sets the token type ID. -/
theorem tokenTypeGate {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w tokenTypeWrite = if op = .enterMint then 1 else 0 := by
  have h : (⟨⟨-(if op = .enterMint then 1 else 0), [(tokenTypeWrite,1),(column "COL_TOKEN_LOAD",-1)]⟩,
      k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 1 rows1
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, Lin.eval, k, sub_eq_add_neg, add_comm, (loadsOff sel sat).2] using h

end ResourceRows
