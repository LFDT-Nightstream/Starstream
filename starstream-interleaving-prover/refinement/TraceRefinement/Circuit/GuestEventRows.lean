import TraceRefinement.Circuit.IoRows
import TraceRefinement.Circuit.StorageRows
import TraceRefinement.Circuit.OutputRows

/-! Per-row guest event schema, semantic owner, and shared Poseidon compression routing
(`COL_IN` → `COL_OUT`). Independent of the specification. -/

open StarstreamCircuit CircuitRow RangeRows PGLApplication ExecutionRows IoRows
open ProtogaLattice ProtogaLattice.Exec.Circuit

namespace GuestEventRows

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

/-- Tagged per-coroutine guest events absorbed into `COL_IN` → `COL_OUT`, matching
`starstream_interleaving_spec::events::EventKind::blocks` and `commitment.rs`. -/
inductive GuestEvent where
  | newUtxo (constructor : Fin 8 → F) (arguments : Fin 4 → F)
  | enterConstructor (constructor : Fin 8 → F) (arguments : Fin 4 → F)
  | yieldBegin
  | registerMethod (method : Fin 8 → F)
  | returnCall (result : Fin 4 → F)
  | callMethod (resource : F) (method : Fin 8 → F) (arguments : Fin 4 → F)
  | enterCall (method : Fin 8 → F) (arguments : Fin 4 → F) (kinds : F) (handles : Fin 4 → F)
  | setStorage (storage : Fin 4 → F) (isToken : F) (tokenTypeId : F)
  | getStorage (storage : Fin 4 → F)
  | raiseEffect (effect : Fin 8 → F) (arguments : Fin 4 → F)
  | enterEffectHandler (frameId : F) (effect : Fin 8 → F) (arguments : Fin 4 → F)
  | exitEffectHandler (result : Fin 4 → F)
  | resumeEffect (result : Fin 4 → F)
  | receiveNewResourceHandle (resource : F)
  | receiveCallResult (result : Fin 4 → F)
  | pushEffectHandlerFrame (frameId : F)
  | addEffectHandler (effect : Fin 8 → F)
  | popEffectHandlerFrame
  | callCoordinator (script : Fin 8 → F) (arguments : Fin 4 → F) (kinds : F) (handles : Fin 4 → F)
  | assertSignedBy (keyLo : F) (keyHi : F)
  | attach (token : F) (destination : F)
  | enterAttach (tokenTypeId : F) (destination : F)
  | upcast (source : F) (result : F)
  | getTokenStorage (storage : Fin 4 → F) (tokenTypeId : F)
  | mint (constructor : Fin 8 → F) (arguments : Fin 4 → F)
  | enterMint (constructor : Fin 8 → F) (arguments : Fin 4 → F) (tokenTypeId : F)
  | hasMethod (resource : F) (method : Fin 8 → F) (present : F)

def GuestEvent.blocks : GuestEvent → List Block
  | .newUtxo m a =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.NewUtxo) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) (a 0) (a 1) (a 2) (a 3) 0 0 0]
  | .enterConstructor m a =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.EnterConstructor) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) (a 0) (a 1) (a 2) (a 3) 0 0 0]
  | .yieldBegin =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.YieldBegin) 0 0 0 0 0 0 0]
  | .registerMethod m =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.RegisterMethod) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) 0 0 0 0 0 0 0]
  | .returnCall r =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.Return) (r 0) (r 1) (r 2) (r 3) 0 0 0]
  | .callMethod res m a =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.CallMethod) res (m 0) (m 1) (m 2) (m 3) (m 4) (m 5),
     mkBlock (m 6) (m 7) (a 0) (a 1) (a 2) (a 3) 0 0]
  | .enterCall m a kinds h =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.EnterCall) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) (a 0) (a 1) (a 2) (a 3) kinds (h 0) (h 1),
     mkBlock (h 2) (h 3) 0 0 0 0 0 0]
  | .setStorage a isTok ty =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.SetStorage) (a 0) (a 1) (a 2) (a 3) isTok ty 0]
  | .getStorage r =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.GetStorage) (r 0) (r 1) (r 2) (r 3) 0 0 0]
  | .raiseEffect m a =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.RaiseEffect) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) (a 0) (a 1) (a 2) (a 3) 0 0 0]
  | .enterEffectHandler fid m a =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.EnterEffectHandler) fid (m 0) (m 1) (m 2) (m 3) (m 4) (m 5),
     mkBlock (m 6) (m 7) (a 0) (a 1) (a 2) (a 3) 0 0]
  | .exitEffectHandler r =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.ExitEffectHandler) (r 0) (r 1) (r 2) (r 3) 0 0 0]
  | .resumeEffect r =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.ResumeEffect) (r 0) (r 1) (r 2) (r 3) 0 0 0]
  | .receiveNewResourceHandle res =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.ReceiveNewResourceHandle) res 0 0 0 0 0 0]
  | .receiveCallResult r =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.ReceiveCallResult) (r 0) (r 1) (r 2) (r 3) 0 0 0]
  | .pushEffectHandlerFrame fid =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.PushEffectHandlerFrame) fid 0 0 0 0 0 0]
  | .addEffectHandler m =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.AddEffectHandler) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) 0 0 0 0 0 0 0]
  | .popEffectHandlerFrame =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.PopEffectHandlerFrame) 0 0 0 0 0 0 0]
  | .callCoordinator m a kinds h =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.CallCoordinator) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) (a 0) (a 1) (a 2) (a 3) kinds (h 0) (h 1),
     mkBlock (h 2) (h 3) 0 0 0 0 0 0]
  | .assertSignedBy lo hi =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.AssertSignedBy) lo hi 0 0 0 0 0]
  | .attach tok dst =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.Attach) tok dst 0 0 0 0 0]
  | .enterAttach ty dst =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.EnterAttach) ty dst 0 0 0 0 0]
  | .upcast src res =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.Upcast) src res 0 0 0 0 0]
  | .getTokenStorage r ty =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.GetTokenStorage) (r 0) (r 1) (r 2) (r 3) ty 0 0]
  | .mint m a =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.Mint) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) (a 0) (a 1) (a 2) (a 3) 0 0 0]
  | .enterMint m a ty =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.EnterMint) (m 0) (m 1) (m 2) (m 3) (m 4) (m 5) (m 6),
     mkBlock (m 7) (a 0) (a 1) (a 2) (a 3) ty 0 0]
  | .hasMethod res m present =>
    [mkBlock (Fin.ofNat _ Encoding.EventTag.HasMethod) res (m 0) (m 1) (m 2) (m 3) (m 4) (m 5),
     mkBlock (m 6) (m 7) present 0 0 0 0 0]

def callHandles (w : circuit.Assignment) : Fin 4 → F :=
  fun i => circuit.env w (column "COL_CALL_HANDLE" i.val)

def opGuestEvent (w : circuit.Assignment) : Opcode → Option GuestEvent
  | .newUtxo => some (.newUtxo (methodFields w) (argFields w))
  | .enterConstructor => some (.enterConstructor (methodFields w) (argFields w))
  | .yieldBegin => some .yieldBegin
  | .registerMethod => some (.registerMethod (methodFields w))
  | .returnCall => some (.returnCall (resultFields w))
  | .callMethod =>
    some (.callMethod (circuit.env w ResourceRows.handle) (methodFields w) (argFields w))
  | .enterCall =>
    some (.enterCall (methodFields w) (argFields w)
      (circuit.env w (column "COL_CALL_RESOURCE_KINDS")) (callHandles w))
  | .setStorage =>
    some (.setStorage (argFields w) (circuit.env w StorageRows.token)
      (circuit.env w ResourceRows.tokenTypeId))
  | .getStorage => some (.getStorage (resultFields w))
  | .raiseEffect => some (.raiseEffect (methodFields w) (argFields w))
  | .enterEffectHandler =>
    some (.enterEffectHandler (circuit.env w (column "COL_EFFECT_FRAME_ID"))
      (methodFields w) (argFields w))
  | .exitEffectHandler => some (.exitEffectHandler (resultFields w))
  | .resumeEffect => some (.resumeEffect (resultFields w))
  | .receiveNewResourceHandle =>
    some (.receiveNewResourceHandle (circuit.env w ResourceRows.handle))
  | .receiveCallResult => some (.receiveCallResult (resultFields w))
  | .pushEffectHandlerFrame =>
    some (.pushEffectHandlerFrame (circuit.env w (column "COL_EFFECT_FRAME_ID")))
  | .addEffectHandler => some (.addEffectHandler (methodFields w))
  | .popEffectHandlerFrame => some .popEffectHandlerFrame
  | .callCoordinator =>
    some (.callCoordinator (methodFields w) (argFields w)
      (circuit.env w (column "COL_CALL_RESOURCE_KINDS")) (callHandles w))
  | .assertSignedBy =>
    some (.assertSignedBy (methodFields w 0) (methodFields w 1))
  | .attach =>
    some (.attach (circuit.env w ResourceRows.handle) (circuit.env w ResourceRows.secondHandle))
  | .enterAttach =>
    some (.enterAttach (circuit.env w ResourceRows.tokenTypeId) (circuit.env w ResourceRows.handle))
  | .upcast =>
    some (.upcast (circuit.env w ResourceRows.secondHandle) (circuit.env w ResourceRows.handle))
  | .getTokenStorage =>
    some (.getTokenStorage (resultFields w) (circuit.env w ResourceRows.tokenTypeId))
  | .mint => some (.mint (methodFields w) (argFields w))
  | .enterMint =>
    some (.enterMint (methodFields w) (argFields w) (circuit.env w ResourceRows.tokenTypeId))
  | .hasMethod =>
    some (.hasMethod (circuit.env w ResourceRows.handle) (methodFields w)
      (circuit.env w (column "COL_METHOD_PRESENT")))
  | .beginExecution | .skipEffectHandler | .preloadMethod | .readAbi
  | .skipConsumed | .finalizeCoordinator | .finishTransaction => none

/-- Semantic packed coroutine ID owning a row's guest event: the loaded/exported coroutine on
storage steps, the entered handler or resumed raiser (`COL_CURR_AFTER`) on effect switches,
and the executing coroutine (`COL_CURR_BEFORE`) on all other steps. -/
def opEventOwner (w : circuit.Assignment) : Opcode → Int
  | .setStorage | .getStorage | .getTokenStorage =>
    word w (column "COL_BOUNDARY_COROUTINE_ID")
  | .enterEffectHandler | .resumeEffect =>
    word w (column "COL_CURR_AFTER")
  | _ =>
    word w (column "COL_CURR_BEFORE")

def rowGuestEntry (w : circuit.Assignment) : Option (Int × GuestEvent) :=
  (eventOpcodes.find? fun op => circuit.env w op.selector == 1).bind fun op =>
    (opGuestEvent w op).map fun ev => (opEventOwner w op, ev)

def rowGuestEvent (w : circuit.Assignment) : Option GuestEvent :=
  (rowGuestEntry w).map Prod.snd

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

local macro "fromGuestChunks" sel:term:max sat:term:max : tactic =>
  `(tactic| first
    | exact exported $sel $sat 6 rows6
    | exact exported $sel $sat 7 rows7
    | exact exported $sel $sat 8 rows8
    | exact exported $sel $sat 42 rows42)

local macro "laneVal" sel:term:max sat:term:max : tactic =>
  `(tactic| first
    | (apply eqCol; fromGuestChunks $sel $sat)
    | (apply eqConst; fromGuestChunks $sel $sat)
    | (apply eqZeroUncond; fromGuestChunks $sel $sat))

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

theorem rowGuestEntry_selected {op : Opcode} {w : circuit.Assignment} (sel : Selected op w) :
    rowGuestEntry w = (opGuestEvent w op).map (fun ev => (opEventOwner w op, ev)) := by
  simp [rowGuestEntry, findSelected sel]

theorem rowGuestEvent_selected {op : Opcode} {w : circuit.Assignment} (sel : Selected op w) :
    rowGuestEvent w = opGuestEvent w op := by
  simp [rowGuestEvent, rowGuestEntry_selected sel]

theorem rowGuestEntry_padding {w : circuit.Assignment} (sel : SelectedColumn paddingSelector w) :
    rowGuestEntry w = none := by
  have noneActive : ∀ op ∈ eventOpcodes, (circuit.env w op.selector == 1) = false := by
    intro op _
    have inSel : op.selector ∈ selectors := by cases op <;> decide
    have ne : op.selector ≠ paddingSelector := by cases op <;> decide
    rw [sel op.selector inSel, ite_eq_right ne]
    rfl
  have h : (eventOpcodes.find? fun op => circuit.env w op.selector == 1) = none :=
    List.find?_eq_none.mpr fun op hop => by simp [noneActive op hop]
  simp [rowGuestEntry, h]

theorem rowGuestEvent_padding {w : circuit.Assignment} (sel : SelectedColumn paddingSelector w) :
    rowGuestEvent w = none := by
  simp [rowGuestEvent, rowGuestEntry_padding sel]

/-- Every active guest-event opcode constrains `COL_EVENT_OWNER` to `opEventOwner w op`. -/
theorem opEventOwner_eq {op : Opcode} {w : circuit.Assignment}
    (hasEv : (opGuestEvent w op).isSome = true) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_EVENT_OWNER") = opEventOwner w op := by
  cases op with
  | beginExecution | skipEffectHandler | preloadMethod | readAbi
  | skipConsumed | finalizeCoordinator | finishTransaction =>
    simp [opGuestEvent] at hasEv
  | enterEffectHandler | resumeEffect =>
    exact (wordEq _ _ (exported sel sat 1 rows1)).trans (transferTarget (by decide) sel sat).symm
  | _ =>
    exact wordEq _ _ (exported sel sat 1 rows1)

/-- Each opcode routes `COL_IN` through slots `0 .. program_blocks` into `COL_OUT`. -/
theorem opGuestStep {compress : Compress} {op : Opcode} {w : circuit.Assignment}
    (sel : Selected op w) (sat : circuit.Sat w) (comp : ImplementsCompression compress w) :
    outRoot w = foldBlocks compress (inRoot w) ((opGuestEvent w op).elim [] GuestEvent.blocks) := by
  cases op with
  | beginExecution | skipEffectHandler | preloadMethod | readAbi
  | skipConsumed | finalizeCoordinator | finishTransaction =>
    funext i; fin_cases i <;> simp only [outRoot, inRoot, opGuestEvent, Option.elim, foldBlocks, List.foldl_nil] <;> laneVal sel sat
  | yieldBegin =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.YieldBegin) 0 0 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, Encoding.EventTag.YieldBegin] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | popEffectHandlerFrame =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.PopEffectHandlerFrame) 0 0 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, Encoding.EventTag.PopEffectHandlerFrame] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | returnCall =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.Return)
        (resultFields w 0) (resultFields w 1) (resultFields w 2) (resultFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, resultFields, Encoding.EventTag.Return] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | getStorage =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.GetStorage)
        (resultFields w 0) (resultFields w 1) (resultFields w 2) (resultFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, resultFields, Encoding.EventTag.GetStorage] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | exitEffectHandler =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.ExitEffectHandler)
        (resultFields w 0) (resultFields w 1) (resultFields w 2) (resultFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, resultFields, Encoding.EventTag.ExitEffectHandler] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | resumeEffect =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.ResumeEffect)
        (resultFields w 0) (resultFields w 1) (resultFields w 2) (resultFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, resultFields, Encoding.EventTag.ResumeEffect] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | receiveCallResult =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.ReceiveCallResult)
        (resultFields w 0) (resultFields w 1) (resultFields w 2) (resultFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, resultFields, Encoding.EventTag.ReceiveCallResult] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | receiveNewResourceHandle =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.ReceiveNewResourceHandle)
        (circuit.env w ResourceRows.handle) 0 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, Encoding.EventTag.ReceiveNewResourceHandle] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | pushEffectHandlerFrame =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.PushEffectHandlerFrame)
        (circuit.env w (column "COL_EFFECT_FRAME_ID")) 0 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, Encoding.EventTag.PushEffectHandlerFrame] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | setStorage =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.SetStorage)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3)
        (circuit.env w StorageRows.token) (circuit.env w ResourceRows.tokenTypeId) 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, argFields, Encoding.EventTag.SetStorage] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | getTokenStorage =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.GetTokenStorage)
        (resultFields w 0) (resultFields w 1) (resultFields w 2) (resultFields w 3)
        (circuit.env w ResourceRows.tokenTypeId) 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, resultFields, Encoding.EventTag.GetTokenStorage] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | assertSignedBy =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.AssertSignedBy)
        (methodFields w 0) (methodFields w 1) 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.AssertSignedBy] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | attach =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.Attach)
        (circuit.env w ResourceRows.handle) (circuit.env w ResourceRows.secondHandle) 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, Encoding.EventTag.Attach] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | enterAttach =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.EnterAttach)
        (circuit.env w ResourceRows.tokenTypeId) (circuit.env w ResourceRows.handle) 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, Encoding.EventTag.EnterAttach] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | upcast =>
    have outEq : outRoot w = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.Upcast)
        (circuit.env w ResourceRows.secondHandle) (circuit.env w ResourceRows.handle) 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, Encoding.EventTag.Upcast] <;> laneVal sel sat
    rw [outEq, comp 0, in0, b0]; rfl
  | registerMethod =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.RegisterMethod)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.RegisterMethod] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7) 0 0 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | addEffectHandler =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.AddEffectHandler)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.AddEffectHandler] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7) 0 0 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | newUtxo =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.NewUtxo)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.NewUtxo] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | enterConstructor =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.EnterConstructor)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.EnterConstructor] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | raiseEffect =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.RaiseEffect)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.RaiseEffect] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | mint =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.Mint)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.Mint] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3) 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | enterMint =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.EnterMint)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.EnterMint] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3)
        (circuit.env w ResourceRows.tokenTypeId) 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | callMethod =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.CallMethod)
        (circuit.env w ResourceRows.handle)
        (methodFields w 0) (methodFields w 1) (methodFields w 2)
        (methodFields w 3) (methodFields w 4) (methodFields w 5) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.CallMethod] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 6) (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3) 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | enterEffectHandler =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.EnterEffectHandler)
        (circuit.env w (column "COL_EFFECT_FRAME_ID"))
        (methodFields w 0) (methodFields w 1) (methodFields w 2)
        (methodFields w 3) (methodFields w 4) (methodFields w 5) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.EnterEffectHandler] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 6) (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3) 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | hasMethod =>
    have outEq : outRoot w = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.HasMethod)
        (circuit.env w ResourceRows.handle)
        (methodFields w 0) (methodFields w 1) (methodFields w 2)
        (methodFields w 3) (methodFields w 4) (methodFields w 5) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.HasMethod] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 6) (methodFields w 7)
        (circuit.env w (column "COL_METHOD_PRESENT")) 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields] <;> laneVal sel sat
    rw [outEq, comp 1, in1, comp 0, in0, b0, b1]; rfl
  | enterCall =>
    have outEq : outRoot w = slotOutput w 2 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in2 : slotInput w 2 = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.EnterCall)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.EnterCall] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3)
        (circuit.env w (column "COL_CALL_RESOURCE_KINDS"))
        (callHandles w 0) (callHandles w 1) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields, callHandles] <;> laneVal sel sat
    have b2 : slotBlock w 2 = mkBlock (callHandles w 2) (callHandles w 3) 0 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, callHandles] <;> laneVal sel sat
    rw [outEq, comp 2, in2, comp 1, in1, comp 0, in0, b0, b1, b2]; rfl
  | callCoordinator =>
    have outEq : outRoot w = slotOutput w 2 := by funext i; fin_cases i <;> laneVal sel sat
    have in0 : slotInput w 0 = inRoot w := by funext i; fin_cases i <;> laneVal sel sat
    have in1 : slotInput w 1 = slotOutput w 0 := by funext i; fin_cases i <;> laneVal sel sat
    have in2 : slotInput w 2 = slotOutput w 1 := by funext i; fin_cases i <;> laneVal sel sat
    have b0 : slotBlock w 0 = mkBlock (Fin.ofNat _ Encoding.EventTag.CallCoordinator)
        (methodFields w 0) (methodFields w 1) (methodFields w 2) (methodFields w 3)
        (methodFields w 4) (methodFields w 5) (methodFields w 6) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, Encoding.EventTag.CallCoordinator] <;> laneVal sel sat
    have b1 : slotBlock w 1 = mkBlock (methodFields w 7)
        (argFields w 0) (argFields w 1) (argFields w 2) (argFields w 3)
        (circuit.env w (column "COL_CALL_RESOURCE_KINDS"))
        (callHandles w 0) (callHandles w 1) := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, methodFields, argFields, callHandles] <;> laneVal sel sat
    have b2 : slotBlock w 2 = mkBlock (callHandles w 2) (callHandles w 3) 0 0 0 0 0 0 := by
      funext i; fin_cases i <;> simp [slotBlock, mkBlock, callHandles] <;> laneVal sel sat
    rw [outEq, comp 2, in2, comp 1, in1, comp 0, in0, b0, b1, b2]; rfl

end GuestEventRows
