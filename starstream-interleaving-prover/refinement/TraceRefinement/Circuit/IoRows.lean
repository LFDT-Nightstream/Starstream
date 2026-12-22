import TraceRefinement.Circuit.Padding
import StarstreamCircuit.Encoding

/-! Row and run routing of the transaction IO commitment chain (`COL_IO_BEFORE` → `COL_IO_AFTER`).
Independent of the specification. -/

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows
open ProtogaLattice ProtogaLattice.Exec.Circuit

namespace IoRows

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

abbrev Digest := Fin 4 → F
abbrev Block := Fin 8 → F
abbrev Compress := Digest → Block → Digest

def zeroDigest : Digest := fun _ => 0

def foldBlocks (compress : Compress) (init : Digest) (blocks : List Block) : Digest :=
  blocks.foldl compress init

def slotInput (w : circuit.Assignment) (s : Fin 3) : Digest :=
  fun i => circuit.env w (column "COL_POSEIDON_INPUT_ROOT" (4 * s.val + i.val))

def slotBlock (w : circuit.Assignment) (s : Fin 3) : Block :=
  fun i => circuit.env w (column "COL_EVENT_BLOCKS" (8 * s.val + i.val))

def slotOutput (w : circuit.Assignment) (s : Fin 3) : Digest :=
  fun i => circuit.env w (column "COL_EVENT_HASHES" (4 * s.val + i.val))

/-- Each of the three shared slots agrees with `compress` on its assigned inputs.
This external hypothesis concerns only the calls in `w`. The refinement proof does
not derive it from the exported permutation constraints. -/
def ImplementsCompression (compress : Compress) (w : circuit.Assignment) : Prop :=
  ∀ s : Fin 3, slotOutput w s = compress (slotInput w s) (slotBlock w s)

def ioBefore (w : circuit.Assignment) : Digest :=
  fun i => circuit.env w (column "COL_IO_BEFORE" i.val)

def ioAfter (w : circuit.Assignment) : Digest :=
  fun i => circuit.env w (column "COL_IO_AFTER" i.val)

def inRoot (w : circuit.Assignment) : Digest :=
  fun i => circuit.env w (column "COL_IN" i.val)

def outRoot (w : circuit.Assignment) : Digest :=
  fun i => circuit.env w (column "COL_OUT" i.val)

def argFields (w : circuit.Assignment) : Fin 4 → F :=
  fun i => circuit.env w (column "COL_ARGUMENT_ROOT" i.val)

def resultFields (w : circuit.Assignment) : Fin 4 → F :=
  fun i => circuit.env w (column "COL_RESULT_ROOT" i.val)

def methodFields (w : circuit.Assignment) : Fin 8 → F :=
  fun i => circuit.env w (column "COL_METHOD_HASH_VALUE" i.val)

def entryFields (w : circuit.Assignment) : Fin 4 → F :=
  fun i => circuit.env w (column "COL_PENDING_RESOURCES_AFTER" i.val)

/-- Tagged transaction records absorbed into `COL_IO`, matching `transaction_commitment.rs`. -/
inductive IoRecord where
  | input (cid : F) (storage : Fin 4 → F)
  | inputMethod (method : Fin 8 → F)
  | entry (script : Fin 8 → F) (arguments : Fin 4 → F) (resourceIds : Fin 4 → F)
  | output (cid : F) (storage : Fin 4 → F) (root : Digest)
  | outputMethod (method : Fin 8 → F)
  | consumed (cid : F) (root : Digest)
  | outputToken (cid : F) (owner : F) (storage : Fin 4 → F) (root : Digest)
  | coordinator (cid : F) (root : Digest)
  | finish

def mkBlock (w0 w1 w2 w3 w4 w5 w6 w7 : F) : Block :=
  ![w0, w1, w2, w3, w4, w5, w6, w7]

def IoRecord.blocks : IoRecord → List Block
  | .input cid s =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.Input) cid (s 0) (s 1) (s 2) (s 3) 0 0]
  | .inputMethod m =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.InputMethod) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) 0 0 0 0 0 0 0]
  | .entry m a ids =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.Entry) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) (a 0) (a 1) (a 2) (a 3) (ids 0) (ids 1) (ids 2),
     mkBlock (ids 3) 0 0 0 0 0 0 0]
  | .output cid s r =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.Output) cid (s 0) (s 1) (s 2) (s 3) (r 0) (r 1),
     mkBlock (r 2) (r 3) 0 0 0 0 0 0]
  | .outputMethod m =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.OutputMethod) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) 0 0 0 0 0 0 0]
  | .consumed cid r =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.Consumed) cid (r 0) (r 1) (r 2) (r 3) 0 0]
  | .outputToken cid owner s r =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.OutputToken) cid owner (s 0) (s 1) (s 2) (s 3) (r 0),
     mkBlock (r 1) (r 2) (r 3) 0 0 0 0 0]
  | .coordinator cid r =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.Coordinator) cid (r 0) (r 1) (r 2) (r 3) 0 0]
  | .finish =>
    [mkBlock (Fin.ofNat _ Encoding.IoTag.Finish) 0 0 0 0 0 0 0]

def opIoRecord (w : circuit.Assignment) : Opcode → Option IoRecord
  | .setStorage =>
    some (.input (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")) (argFields w))
  | .preloadMethod =>
    some (.inputMethod (methodFields w))
  | .beginExecution =>
    some (.entry (methodFields w) (argFields w) (entryFields w))
  | .getStorage =>
    some (.output (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")) (resultFields w) (outRoot w))
  | .getTokenStorage =>
    some (.outputToken (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID"))
      (circuit.env w ResourceRows.outputTokenOwner) (resultFields w) (outRoot w))
  | .readAbi =>
    some (.outputMethod (methodFields w))
  | .skipConsumed =>
    some (.consumed (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID")) (inRoot w))
  | .finalizeCoordinator =>
    some (.coordinator (circuit.env w (column "COL_EVENT_OWNER")) (inRoot w))
  | .finishTransaction =>
    some .finish
  | _ => none

def rowIoRecord (w : circuit.Assignment) : Option IoRecord :=
  (eventOpcodes.find? fun op => circuit.env w op.selector == 1).bind (opIoRecord w)

def rowIoBlocks (w : circuit.Assignment) : List Block :=
  match rowIoRecord w with
  | some r => r.blocks
  | none => []

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩

private theorem eqCol {w : circuit.Assignment} (a b : Nat)
    (h : (⟨k 1, ⟨0, [(a, 1), (b, -1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    circuit.env w a = circuit.env w b := by
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg] using h

private theorem eqConst {w : circuit.Assignment} (a : Nat) (v : F)
    (h : (⟨k 1, ⟨-v, [(a, 1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    circuit.env w a = v := by
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm] using h

private theorem eqZeroUncond {w : circuit.Assignment} (a : Nat)
    (h : (⟨⟨0, [(a, 1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    circuit.env w a = 0 := by
  simpa [Row.holds_bilinear, k, Lin.eval] using h

local macro "fromIoChunks" sel:term:max sat:term:max : tactic =>
  `(tactic| first
    | exact exported $sel $sat 6 rows6
    | exact exported $sel $sat 7 rows7
    | exact exported $sel $sat 8 rows8
    | exact exported $sel $sat 42 rows42
    | exact exported $sel $sat 43 rows43)

local macro "laneVal" sel:term:max sat:term:max : tactic =>
  `(tactic| first
    | (apply eqCol; fromIoChunks $sel $sat)
    | (apply eqConst; fromIoChunks $sel $sat)
    | (apply eqZeroUncond; fromIoChunks $sel $sat))

private theorem findSelected {op : Opcode} {w : circuit.Assignment} (sel : Selected op w) :
    (eventOpcodes.find? fun op' => circuit.env w op'.selector == 1) = some op := by
  have pred : ∀ x : Opcode, (circuit.env w x.selector == 1) = (x.selector == op.selector) := by
    intro x
    have inSel : x.selector ∈ selectors := by cases x <;> decide
    rw [sel x.selector inSel]
    by_cases h : x.selector = op.selector
    · simp [h]
    · simp [h]
  rw [funext pred]
  cases op <;> decide

theorem rowIoRecord_selected {op : Opcode} {w : circuit.Assignment} (sel : Selected op w) :
    rowIoRecord w = opIoRecord w op := by
  simp [rowIoRecord, findSelected sel]

theorem rowIoRecord_padding {w : circuit.Assignment} (sel : SelectedColumn paddingSelector w) :
    rowIoRecord w = none := by
  have noneActive : ∀ op ∈ eventOpcodes, (circuit.env w op.selector == 1) = false := by
    intro op _
    have inSel : op.selector ∈ selectors := by cases op <;> decide
    have ne : op.selector ≠ paddingSelector := by cases op <;> decide
    rw [sel op.selector inSel, ite_eq_right ne]
    rfl
  have h : (eventOpcodes.find? fun op => circuit.env w op.selector == 1) = none :=
    List.find?_eq_none.mpr fun op hop => by simp [noneActive op hop]
  simp [rowIoRecord, h]

private theorem executionIoStable {op : Opcode} {w : circuit.Assignment}
    (exec : op.isExecution = true) (sel : Selected op w) (sat : circuit.Sat w) :
    ioAfter w = ioBefore w := by
  funext i
  cases op <;> first
    | contradiction
    | (fin_cases i <;> simp only [ioAfter, ioBefore] <;> laneVal sel sat)

theorem opIoStep {compress : Compress} {op : Opcode} {w : circuit.Assignment}
    (sel : Selected op w) (sat : circuit.Sat w) (comp : ImplementsCompression compress w) :
    ioAfter w = foldBlocks compress (ioBefore w) ((opIoRecord w op).elim [] IoRecord.blocks) := by
  by_cases exec : op.isExecution = true
  · have noRec : opIoRecord w op = none := by cases op <;> first | contradiction | rfl
    rw [noRec]
    exact executionIoStable exec sel sat
  · cases op with
    | setStorage =>
      have outEq : ioAfter w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
      have inEq : slotInput w 1 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have b1 : slotBlock w 1 = mkBlock (Fin.ofNat _ Encoding.IoTag.Input)
          (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID"))
          (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3) 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, argFields, Encoding.IoTag.Input] <;> laneVal sel sat
      rw [outEq, comp 1, inEq, b1]
      rfl
    | preloadMethod =>
      have outEq : ioAfter w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
      have in0 : slotInput w 0 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
      have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.IoTag.InputMethod)
          (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
          (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.IoTag.InputMethod] <;> laneVal sel sat
      have b1 : slotBlock w 1 = mkBlock (methodFields w 7) 0 0 0 0 0 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields] <;> laneVal sel sat
      rw [outEq, comp 1, in1, comp 0, in0, b0, b1]
      rfl
    | beginExecution =>
      have outEq : ioAfter w = slotOutput w 2 := by funext i; fin_cases i <;> laneVal sel sat
      have in0 : slotInput w 0 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
      have in2 : slotInput w 2 = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
      have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.IoTag.Entry)
          (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
          (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.IoTag.Entry] <;> laneVal sel sat
      have b1 : slotBlock w 1 = mkBlock (methodFields w 7)
          (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3)
          (entryFields w 0) (entryFields w 1) (entryFields w 2) := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields, entryFields] <;> laneVal sel sat
      have b2 : slotBlock w 2 = mkBlock (entryFields w 3) 0 0 0 0 0 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, entryFields] <;> laneVal sel sat
      rw [outEq, comp 2, in2, comp 1, in1, comp 0, in0, b0, b1, b2]
      rfl
    | getStorage =>
      have outEq : ioAfter w = slotOutput w 2 := by funext i; fin_cases i <;> laneVal sel sat
      have in1 : slotInput w 1 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have in2 : slotInput w 2 = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
      have b1 : slotBlock w 1 = mkBlock (Fin.ofNat _ Encoding.IoTag.Output)
          (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID"))
          (resultFields w 0) (resultFields w 1) (resultFields w 2) (resultFields w 3)
          (outRoot w 0) (outRoot w 1) := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, resultFields, outRoot, Encoding.IoTag.Output] <;> laneVal sel sat
      have b2 : slotBlock w 2 = mkBlock (outRoot w 2) (outRoot w 3) 0 0 0 0 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, outRoot] <;> laneVal sel sat
      rw [outEq, comp 2, in2, comp 1, in1, b1, b2]
      rfl
    | getTokenStorage =>
      have outEq : ioAfter w = slotOutput w 2 := by funext i; fin_cases i <;> laneVal sel sat
      have in1 : slotInput w 1 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have in2 : slotInput w 2 = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
      have b1 : slotBlock w 1 = mkBlock (Fin.ofNat _ Encoding.IoTag.OutputToken)
          (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID"))
          (circuit.env w ResourceRows.outputTokenOwner)
          (resultFields w 0) (resultFields w 1) (resultFields w 2) (resultFields w 3) (outRoot w 0) := by
        funext i; fin_cases i <;>
          simp [slotBlock, mkBlock, resultFields, outRoot, ResourceRows.outputTokenOwner, Encoding.IoTag.OutputToken] <;>
          laneVal sel sat
      have b2 : slotBlock w 2 = mkBlock (outRoot w 1) (outRoot w 2) (outRoot w 3) 0 0 0 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, outRoot] <;> laneVal sel sat
      rw [outEq, comp 2, in2, comp 1, in1, b1, b2]
      rfl
    | readAbi =>
      have outEq : ioAfter w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
      have in0 : slotInput w 0 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
      have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.IoTag.OutputMethod)
          (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
          (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.IoTag.OutputMethod] <;> laneVal sel sat
      have b1 : slotBlock w 1 = mkBlock (methodFields w 7) 0 0 0 0 0 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields] <;> laneVal sel sat
      rw [outEq, comp 1, in1, comp 0, in0, b0, b1]
      rfl
    | skipConsumed =>
      have outEq : ioAfter w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
      have in0 : slotInput w 0 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.IoTag.Consumed)
          (circuit.env w (column "COL_BOUNDARY_COROUTINE_ID"))
          (inRoot w 0) (inRoot w 1) (inRoot w 2) (inRoot w 3) 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, inRoot, Encoding.IoTag.Consumed] <;> laneVal sel sat
      rw [outEq, comp 0, in0, b0]
      rfl
    | finalizeCoordinator =>
      have outEq : ioAfter w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
      have in0 : slotInput w 0 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.IoTag.Coordinator)
          (circuit.env w (column "COL_EVENT_OWNER"))
          (inRoot w 0) (inRoot w 1) (inRoot w 2) (inRoot w 3) 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, inRoot, Encoding.IoTag.Coordinator] <;> laneVal sel sat
      rw [outEq, comp 0, in0, b0]
      rfl
    | finishTransaction =>
      have outEq : ioAfter w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
      have in0 : slotInput w 0 = ioBefore w := by funext i; fin_cases i <;> laneVal sel sat
      have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.IoTag.Finish) 0 0 0 0 0 0 0 := by
        funext i; fin_cases i <;> simp [slotBlock, mkBlock, Encoding.IoTag.Finish] <;> laneVal sel sat
      rw [outEq, comp 0, in0, b0]
      rfl
    | _ => exact absurd rfl exec

/-- Extract the 4-lane IO digest from a carried boundary vector. -/
def ioDigest (carried : List F) : Digest :=
  let columns := (circuit.continuity.flatMap (·.links)).map Prod.snd
  fun i => carried[columns.idxOf (column "COL_IO_BEFORE" i.val)]!

theorem ioDigest_stateIn (w : circuit.Assignment) : ioDigest (circuit.stateIn w) = ioBefore w := by
  funext i; fin_cases i <;> rfl

theorem ioDigest_stateOut (w : circuit.Assignment) : ioDigest (circuit.stateOut w) = ioAfter w := by
  funext i; fin_cases i <;> rfl

/-- Every satisfied row (including padding) advances `COL_IO` by absorbing `rowIoBlocks w`. -/
theorem rowIoStep {compress : Compress} {w : circuit.Assignment}
    (sat : circuit.Sat w) (comp : ImplementsCompression compress w) :
    ioAfter w = foldBlocks compress (ioBefore w) (rowIoBlocks w) := by
  have covered : ∀ c ∈ selectors, c = paddingSelector ∨
      c ∈ eventOpcodes.map Opcode.selector := by decide
  obtain ⟨c, mem, selected⟩ := oneHot sat
  by_cases pad : c = paddingSelector
  · subst c
    rw [rowIoBlocks, rowIoRecord_padding selected, foldBlocks, List.foldl]
    have eq := congrArg ioDigest (Padding.carried selected sat)
    rwa [ioDigest_stateOut, ioDigest_stateIn] at eq
  · obtain ⟨op, _, rfl⟩ := List.mem_map.mp ((covered c mem).resolve_left pad)
    rw [rowIoBlocks, rowIoRecord_selected selected]
    cases h : opIoRecord w op <;> simpa [h] using opIoStep selected sat comp

private theorem walkIoChain {compress : Compress} (rows : List circuit.Assignment)
    {input output : List F}
    (firstRow : rows.head?.map circuit.stateIn = some input)
    (lastRow : rows.getLast?.map circuit.stateOut = some output)
    (chain : rows.IsChain (fun a b => circuit.stateOut a = circuit.stateIn b))
    (satisfied : ∀ w ∈ rows, circuit.Sat w)
    (compressionCorrect : ∀ w ∈ rows, ImplementsCompression compress w) :
    ioDigest output = foldBlocks compress (ioDigest input) ((rows.filterMap rowIoRecord).flatMap IoRecord.blocks) := by
  induction rows generalizing input with
  | nil => simp at firstRow
  | cons w ws ih =>
    simp only [List.head?_cons, Option.map_some, Option.some.injEq] at firstRow
    subst input
    have step := rowIoStep (satisfied w List.mem_cons_self) (compressionCorrect w List.mem_cons_self)
    have blocksEq : rowIoBlocks w = ([w].filterMap rowIoRecord).flatMap IoRecord.blocks := by
      unfold rowIoBlocks
      cases h : rowIoRecord w <;> simp [h]
    cases ws with
    | nil =>
      simp only [List.getLast?_singleton, Option.map_some, Option.some.injEq] at lastRow
      subst output
      rw [ioDigest_stateOut, ioDigest_stateIn, step, blocksEq]
    | cons next tail =>
      have link : circuit.stateOut w = circuit.stateIn next := (List.isChain_cons_cons.mp chain).1
      have rest := ih (input := circuit.stateIn next) rfl (by simpa using lastRow)
        (List.isChain_cons_cons.mp chain).2
        (fun z hz => satisfied z (List.mem_cons_of_mem _ hz))
        (fun z hz => compressionCorrect z (List.mem_cons_of_mem _ hz))
      rw [← link, ioDigest_stateOut, step] at rest
      have cat : ((w :: next :: tail).filterMap rowIoRecord).flatMap IoRecord.blocks =
          rowIoBlocks w ++ ((next :: tail).filterMap rowIoRecord).flatMap IoRecord.blocks := by
        rw [show w :: next :: tail = [w] ++ (next :: tail) from rfl, List.filterMap_append,
          List.flatMap_append, ← blocksEq]
      rw [ioDigest_stateIn, cat, foldBlocks, List.foldl_append]
      exact rest

/-- Across any valid circuit run, the carried IO digest folds `compress` over the emitted IO records. -/
theorem runIoChain {compress : Compress} {input output : List F} {initial final} {rows : List circuit.Assignment}
    (run : circuit.ValidRun input output initial final rows)
    (compressionCorrect : ∀ w ∈ rows, ImplementsCompression compress w) :
    ioDigest output = foldBlocks compress (ioDigest input) ((rows.filterMap rowIoRecord).flatMap IoRecord.blocks) :=
  walkIoChain rows run.1 run.2.1 run.2.2.2.1 (fun w hw => (run.2.2.1 w hw).1) compressionCorrect

end IoRows
