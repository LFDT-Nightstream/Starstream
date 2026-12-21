import TraceRefinement.Circuit.SignerROM
import TraceRefinement.Circuit.PopEffectHandlerFrame

open StarstreamCircuit CircuitRow RangeRows PGLApplication
open PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit

namespace ExecutionRows

set_option maxRecDepth 8192
set_option maxHeartbeats 1500000

inductive Opcode | assertSignedBy | upcast | hasMethod | popEffectHandlerFrame | pushEffectHandlerFrame | addEffectHandler
  | raiseEffect | skipEffectHandler | enterEffectHandler | exitEffectHandler | resumeEffect
  | receiveCallResult | returnCall | newUtxo | enterConstructor | receiveNewResourceHandle | mint | enterMint | attach | enterAttach
  | yieldBegin | registerMethod | getStorage | getTokenStorage | finalizeCoordinator | finishTransaction | readAbi | skipConsumed | beginExecution | setStorage | preloadMethod | callMethod | enterCall | callCoordinator
deriving DecidableEq

/-- All opcodes with an event. Padding has its own selector. -/
def eventOpcodes : List Opcode :=
  [.assertSignedBy, .hasMethod, .callMethod, .callCoordinator, .enterCall, .upcast, .attach, .enterAttach, .yieldBegin, .registerMethod,
   .setStorage, .preloadMethod, .beginExecution, .getStorage, .getTokenStorage, .skipConsumed, .readAbi, .finalizeCoordinator, .finishTransaction,
   .popEffectHandlerFrame, .pushEffectHandlerFrame, .addEffectHandler,
   .raiseEffect, .skipEffectHandler, .enterEffectHandler, .exitEffectHandler, .resumeEffect,
   .receiveCallResult, .returnCall, .newUtxo, .enterConstructor, .mint, .enterMint, .receiveNewResourceHandle]

def Opcode.selector : Opcode → Nat
  | .hasMethod => column "COL_SEL_HAS_METHOD"
  | .upcast => column "COL_SEL_UPCAST"
  | .assertSignedBy => SignerROM.assertSignedBySelector
  | .popEffectHandlerFrame => PopEffectHandlerFrame.popEffectHandlerFrameSelector
  | .pushEffectHandlerFrame => column "COL_SEL_PUSH_EFFECT_HANDLER_FRAME"
  | .addEffectHandler => column "COL_SEL_ADD_EFFECT_HANDLER"
  | .raiseEffect => column "COL_SEL_RAISE_EFFECT"
  | .skipEffectHandler => column "COL_SEL_SKIP_EFFECT_HANDLER"
  | .enterEffectHandler => column "COL_SEL_ENTER_EFFECT_HANDLER"
  | .exitEffectHandler => column "COL_SEL_EXIT_EFFECT_HANDLER"
  | .resumeEffect => column "COL_SEL_RESUME_EFFECT"
  | .receiveCallResult => column "COL_SEL_RECEIVE_CALL_RESULT"
  | .returnCall => column "COL_SEL_RETURN"
  | .receiveNewResourceHandle => column "COL_SEL_RECEIVE_NEW_RESOURCE_HANDLE"
  | .readAbi => column "COL_SEL_READ_ABI"
  | .getTokenStorage => column "COL_SEL_GET_TOKEN_STORAGE"
  | .finishTransaction => column "COL_SEL_FINISH_TRANSACTION"
  | .finalizeCoordinator => column "COL_SEL_FINALIZE_COORDINATOR"
  | .getStorage => column "COL_SEL_GET_STORAGE"
  | .skipConsumed => column "COL_SEL_SKIP_CONSUMED"
  | .beginExecution => column "COL_SEL_BEGIN_EXECUTION"
  | .setStorage => column "COL_SEL_SET_STORAGE"
  | .preloadMethod => column "COL_SEL_PRELOAD_METHOD"
  | .registerMethod => column "COL_SEL_REGISTER_METHOD"
  | .yieldBegin => column "COL_SEL_YIELD_BEGIN"
  | .enterAttach => column "COL_SEL_ENTER_ATTACH"
  | .enterCall => column "COL_SEL_ENTER_CALL"
  | .callCoordinator => column "COL_SEL_CALL_COORDINATOR"
  | .callMethod => column "COL_SEL_CALL_METHOD"
  | .attach => column "COL_SEL_ATTACH"
  | .mint => column "COL_SEL_MINT"
  | .enterMint => column "COL_SEL_ENTER_MINT"
  | .newUtxo => column "COL_SEL_NEW_UTXO"
  | .enterConstructor => column "COL_SEL_ENTER_CONSTRUCTOR"

def Opcode.isExecution : Opcode → Bool
  | .preloadMethod | .setStorage | .beginExecution | .getStorage | .getTokenStorage | .finalizeCoordinator | .finishTransaction | .readAbi | .skipConsumed => false
  | _ => true

def constructorCall (minting : Bool) : Opcode := if minting then .mint else .newUtxo
def constructorEntry (minting : Bool) : Opcode := if minting then .enterMint else .enterConstructor

/-- The opcodes that push a call frame. -/
def Opcode.pushes : Opcode → Bool
  | .raiseEffect | .newUtxo | .mint | .attach | .callMethod | .callCoordinator | .beginExecution => true
  | _ => false

-- These operations share a live guest phase and preserve the current coroutine and call stack.
inductive GuestOpcode | assertSignedBy | upcast | hasMethod | popEffectHandlerFrame | pushEffectHandlerFrame | addEffectHandler
deriving DecidableEq

def GuestOpcode.rowOpcode : GuestOpcode → Opcode
  | .hasMethod => .hasMethod
  | .upcast => .upcast
  | .assertSignedBy => .assertSignedBy
  | .popEffectHandlerFrame => .popEffectHandlerFrame
  | .pushEffectHandlerFrame => .pushEffectHandlerFrame
  | .addEffectHandler => .addEffectHandler

def GuestOpcode.selector (op : GuestOpcode) := op.rowOpcode.selector

private def oneHotRows := rows0.filter (·.label == "opcode selectors are one-hot")

def selectors :=
  match oneHotRows with
  | [r] => r.row.a.terms.map Prod.fst
  | _ => []

/-- The entire selector vector agrees with the chosen column, including for padding. -/
def SelectedColumn (selector : Nat) (w : circuit.Assignment) : Prop :=
  ∀ c ∈ selectors, circuit.env w c = if c = selector then 1 else 0

def Selected (op : Opcode) (w : circuit.Assignment) : Prop := SelectedColumn op.selector w

def paddingSelector := column "COL_SEL_PADDING"

theorem Selected.active {op w} (h : Selected op w) : circuit.env w op.selector = 1 := by
  have mem : op.selector ∈ selectors := by cases op <;> decide
  simpa using h _ mem

private theorem countActive (env : Nat → F) (cs : List Nat)
    (bits : ∀ c ∈ cs, env c = 0 ∨ env c = 1) :
    (cs.map env).sum = Fin.ofNat Params.v1Modulus (cs.filter (fun c => env c = 1)).length := by
  induction cs with
  | nil => rfl
  | cons c cs ih =>
    have tail := ih (fun _ h => bits _ (List.mem_cons_of_mem _ h))
    have hz : (0 : F) ≠ 1 := by decide
    rcases bits c List.mem_cons_self with h | h <;>
      simp [h, tail, hz, Nat.add_comm]
    exact Fin.add_ofNat (1 : F) _

/-- The circuit selects exactly one column, including on padding rows. -/
theorem oneHot {w} (sat : circuit.Sat w) :
    ∃ c ∈ selectors, SelectedColumn c w := by
  have bitRows : ∀ c ∈ selectors, bitRow c ∈ rows47.map TaggedRow.row ∨
      bitRow c ∈ rows49.map TaggedRow.row ∨ bitRow c ∈ rows74.map TaggedRow.row := by decide
  have bits (c) (hc : c ∈ selectors) := bit_of_row w sat c (by
    rcases bitRows c hc with h | h | h
    · exact fromChunk _ rfl 47 rfl h
    · exact fromChunk _ rfl 49 rfl h
    · exact fromChunk _ rfl 74 rfl h)
  let sumRow : Row Params.v1Modulus := ⟨lc (selectors.map (fun c => (c,1))), varLC one, varLC one, 0⟩
  have mem : sumRow ∈ rows0.map TaggedRow.row := by decide
  have h := sat.2 _ (fromChunk _ rfl 0 rfl mem)
  have hone : circuit.env w one = 1 := sat.1
  simp [sumRow, Row.holds_bilinear, lc, varLC, Lin.eval, hone, List.map_map, Function.comp_def] at h
  let live := selectors.filter (fun c => circuit.env w c = 1)
  have eq : Fin.ofNat Params.v1Modulus live.length = 1 := (countActive _ _ bits).symm.trans h
  have small : live.length < Params.v1Modulus := (List.length_filter_le ..).trans_lt (by decide : selectors.length < Params.v1Modulus)
  have len := congrArg Fin.val eq
  change live.length % Params.v1Modulus = 1 at len
  rw [Nat.mod_eq_of_lt small] at len
  obtain ⟨only, singleton⟩ := List.length_eq_one_iff.mp len
  have memLive (c) (hc : c ∈ selectors) (on : circuit.env w c = 1) : c = only := by
    have member : c ∈ live := List.mem_filter.mpr ⟨hc, by simp [on]⟩
    simpa [singleton] using member
  have member : only ∈ live := by simp [singleton]
  obtain ⟨col, active⟩ := List.mem_filter.mp member
  refine ⟨only, col, ?_⟩
  intro c hc
  by_cases same : c = only
  · simpa [same] using of_decide_eq_true active
  · simp only [same, ↓reduceIte]
    exact (bits c hc).resolve_right fun on => same (memLive c hc on)

private def known (selector : Nat) (c : Nat) : Option F :=
  if c = circuit.oneColumn then some 1
  else if c ∈ selectors then some (if c = selector then 1 else 0) else none

private def specialize (selector : Nat) (ts : List (Nat × F)) : Lin Params.v1Modulus :=
  match ts with
  | [] => ⟨0, []⟩
  | (c, k) :: rest =>
    let tail := specialize selector rest
    match known selector c with
    | some v => ⟨k * v + tail.const, tail.terms⟩
    | none => ⟨tail.const, (c,k) :: tail.terms⟩

private theorem specialize_eval {selector w} (sel : SelectedColumn selector w) (one : circuit.env w circuit.oneColumn = 1)
    (ts : List (Nat × F)) : (specialize selector ts).eval (circuit.env w) = (lc ts).eval (circuit.env w) := by
  induction ts with
  | nil => rfl
  | cons p rest ih =>
    obtain ⟨c,k⟩ := p
    simp [lc, Lin.eval] at ih
    cases h : known selector c with
    | none => simp [specialize, h, Lin.eval, lc, ← ih, add_left_comm]
    | some v =>
      have hv : circuit.env w c = v := by
        unfold known at h
        split at h
        · rename_i he
          rw [he, one, ← Option.some.inj h]
        · split at h
          · rename_i hm
            exact (sel c hm).trans (Option.some.inj h)
          · contradiction
      simp [specialize, h, Lin.eval, lc, hv, ← ih, add_assoc]

private def specializeRow (selector : Nat) (r : Row Params.v1Modulus) : Row Params.v1Modulus :=
  let reduce (l : Lin Params.v1Modulus) :=
    let s := specialize selector l.terms
    { s with const := l.const + s.const }
  ⟨reduce r.a, reduce r.b, reduce r.c, r.s⟩

private theorem specialized {selector w} (sel : SelectedColumn selector w) (sat : circuit.Sat w)
    {r : Row Params.v1Modulus} {chunk : List TaggedRow} (n : Nat)
    (chunks : List (List TaggedRow)) (flattened : chunks.flatten = circuit.constraints)
    (idx : chunks[n]? = some chunk)
    (mem : r ∈ chunk.map (fun t => specializeRow selector t.row)) : r.Holds (circuit.env w) := by
  obtain ⟨tag, ht, rfl⟩ := List.mem_map.mp mem
  have h := sat.2 _ (fromChunk chunks flattened n idx (List.mem_map_of_mem ht))
  have eval (l : Lin Params.v1Modulus) :
      (⟨l.const + (specialize selector l.terms).const, (specialize selector l.terms).terms⟩ :
        Lin Params.v1Modulus).eval (circuit.env w) = l.eval (circuit.env w) := by
    have e := specialize_eval sel sat.1 l.terms
    simpa [Lin.eval, lc, add_assoc] using congrArg (l.const + ·) e
  exact (Row.holds_congr (r := specializeRow selector tag.row) (r' := tag.row) (eval tag.row.a) (eval tag.row.b)
    (eval tag.row.c) rfl).mpr h

private def k (v : F) : Lin Params.v1Modulus := ⟨v, []⟩
private def delta (a b : Nat) := lc [(a,1),(b,-1)]

/-- A selected equality constraint identifies the integer values of its two columns. -/
theorem wordEq {w : circuit.Assignment} (a b : Nat)
    (h : (⟨k 1, delta a b, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    word w a = word w b := by
  have eq : circuit.env w a = circuit.env w b := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, delta, lc, Lin.eval, sub_eq_add_neg] using h
  exact congrArg (fun x : F => (x.val : Int)) eq

/-- A row written out here holds once it is found in the named export chunk,
after substituting the opcode's selectors and the constant column. -/
scoped macro "exported" sel:term:max sat:term:max n:num chunk:term:max : term =>
  `(specialized $sel $sat $n _ rfl (chunk := $chunk) rfl (by decide))

private def plusOne (c : Nat) := (⟨1, [(c,-1)]⟩ : Lin Params.v1Modulus)

abbrev GuestSelected (op : GuestOpcode) := Selected op.rowOpcode

theorem phasePreserved {op w} (sel : GuestSelected op w) (sat : circuit.Sat w) :
    word w (column "COL_CURR_PHASE_AFTER") = word w (column "COL_CURR_PHASE_BEFORE") := by
  apply wordEq
  cases op <;> exact exported sel sat 5 rows5

theorem stackPreserved {op w} (sel : GuestSelected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_SP_AFTER") = word w (column "COL_CALL_SP_BEFORE") := by
  apply wordEq
  cases op <;> exact exported sel sat 2 rows2

/-- Guest instructions that leave the effect scopes and their registrations alone. -/
def GuestOpcode.keepsScopes : GuestOpcode → Bool
  | .assertSignedBy | .upcast | .hasMethod => true
  | _ => false

theorem guestScopeStable {op : GuestOpcode} {w} (keeps : op.keepsScopes = true)
    (sel : GuestSelected op w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  constructor <;> apply wordEq <;> cases op <;>
    first | exact absurd keeps (by decide) | exact exported sel sat 5 rows5

theorem addDepth {w} (sel : GuestSelected .addEffectHandler w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  apply wordEq
  exact exported sel sat 5 rows5

/-- These rows transfer the turn to the call target. -/
def Opcode.transfers : Opcode → Bool
  | .raiseEffect | .enterEffectHandler | .resumeEffect | .returnCall | .newUtxo | .mint | .attach | .callMethod | .callCoordinator | .beginExecution => true
  | _ => false

theorem rowCurrPreserved {op w} (ok : Opcode.transfers op = false) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CURR_AFTER") = word w (column "COL_CURR_BEFORE") := by
  have h : (⟨k 0, delta (column "COL_CALL_TARGET") (column "COL_CURR_BEFORE"), delta (column "COL_CURR_AFTER") (column "COL_CURR_BEFORE"), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> first | exact absurd ok (by decide) | exact exported sel sat 1 rows1
  have eq : circuit.env w (column "COL_CURR_AFTER") = circuit.env w (column "COL_CURR_BEFORE") := by
    apply sub_eq_zero.mp
    simpa [k, delta, lc, Lin.eval, sub_eq_add_neg] using ((Row.holds_bilinear _ _ _ _).mp h).symm
  exact congrArg (fun x : F => (x.val : Int)) eq

theorem currPreserved {op w} (sel : GuestSelected op w) (sat : circuit.Sat w) :
    word w (column "COL_CURR_AFTER") = word w (column "COL_CURR_BEFORE") := rowCurrPreserved (by cases op <;> decide) sel sat

theorem rowRunning {op w} (sel : Selected op w) (sat : circuit.Sat w)
    (exec : op.isExecution = true) :
    word w (column "COL_TX_PHASE_BEFORE") = 1 ∧ word w (column "COL_TX_PHASE_AFTER") = 1 := by
  have before : (⟨k 1, ⟨-1, [((column "COL_TX_PHASE_BEFORE"),1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> first | exact absurd exec (by decide) | exact exported sel sat 0 rows0
  have aft : (⟨k 1, ⟨-1, [((column "COL_TX_PHASE_AFTER"),1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> first | exact absurd exec (by decide) | exact exported sel sat 0 rows0
  have get (c : Nat) (h : (⟨k 1, ⟨-1, [(c,1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
      word w c = 1 := by
    have eq : circuit.env w c = 1 := by
      apply sub_eq_zero.mp
      simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm] using h
    unfold word
    rw [eq]
    rfl
  exact ⟨get _ before, get _ aft⟩

theorem nonzero {w : circuit.Assignment} {a inv : Nat}
    (h : (⟨varLC a, varLC inv, k 1, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) : 0 < word w a := by
  have hn : circuit.env w a ≠ 0 := by
    intro hz
    have h := (Row.holds_bilinear _ _ _ _).mp h
    simp [varLC, lc, k, Lin.eval, hz] at h
    exact absurd h (by decide)
  have hv : (circuit.env w a).val ≠ 0 := fun he => hn (Fin.ext he)
  unfold word
  omega

theorem rowStackPositive {op w} (sel : Selected op w) (sat : circuit.Sat w)
    (exec : op.isExecution = true) : 0 < word w (column "COL_CALL_SP_BEFORE") := by
  apply nonzero (inv := column "COL_CALL_SP_BEFORE_INVERSE")
  cases op <;> first | exact absurd exec (by decide) | exact exported sel sat 0 rows0

/-- No execution opcode runs for coroutine code zero, the transaction context. -/
theorem rowCoroutinePositive {op w} (sel : Selected op w) (sat : circuit.Sat w)
    (exec : op.isExecution = true) : 0 < word w (column "COL_CURR_BEFORE") := by
  apply nonzero (inv := column "COL_CURR_BEFORE_INVERSE")
  cases op <;> first | exact absurd exec (by decide) | exact exported sel sat 0 rows0

theorem running {op w} (sel : GuestSelected op w) (sat : circuit.Sat w) :
    word w (column "COL_TX_PHASE_BEFORE") = 1 ∧ word w (column "COL_TX_PHASE_AFTER") = 1 := rowRunning sel sat (by cases op <;> decide)

theorem stackPositive {op w} (sel : GuestSelected op w) (sat : circuit.Sat w) :
    0 < word w (column "COL_CALL_SP_BEFORE") := rowStackPositive sel sat (by cases op <;> decide)

theorem popDepthPositive {w} (sel : GuestSelected .popEffectHandlerFrame w) (sat : circuit.Sat w) :
    0 < word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  apply nonzero (inv := column "COL_EFFECT_DEPTH_INVERSE")
  exact exported sel sat 5 rows5

theorem parentPort {w} (sel : GuestSelected .popEffectHandlerFrame w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_EFFECT_SCOPE_READ") = 1 := by
  have h : (⟨plusOne (column "COL_EFFECT_SCOPE_READ"), k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 5 rows5
  apply Eq.symm
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, plusOne, k, Lin.eval, sub_eq_add_neg] using h

private def phaseBefore := column "COL_CURR_PHASE_BEFORE"
/-- The range-check bits of the incoming phase, read off its packing row. -/
private def phaseBit (i : Nat) := (termsFor rows85 "COL_CURR_PHASE_BEFORE" phaseBefore)[i]!.1
private def middleBits := column "COL_PHASE_BEFORE_BITS_1_AND_2"

theorem guestPhase {op w} (sel : GuestSelected op w) (sat : circuit.Sat w) : word w (column "COL_CURR_PHASE_BEFORE") < 6 := by
  have product : (⟨varLC (phaseBit 1), varLC (phaseBit 2), varLC middleBits, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 5 rows5
  have gate : (⟨k 1, lc [(phaseBit 3,1),(middleBits,1)], k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 5 rows5
  have packed : (⟨lc [(phaseBit 0,1),(phaseBit 1,2),(phaseBit 2,4),(phaseBit 3,8)], k 1, varLC phaseBefore, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> exact exported sel sat 85 rows85
  simp [Row.holds_bilinear, varLC, lc, k, Lin.eval] at product gate packed
  rw [← product] at gate
  unfold word
  change ((circuit.env w phaseBefore).val : Int) < 6
  rw [← packed]
  have bit (i : Nat) (h : bitRow (phaseBit i) ∈ rows85.map TaggedRow.row) :=
    bit_of_row w sat _ (fromChunk _ rfl 85 rfl h)
  rcases bit 0 (by decide) with h₀ | h₀ <;>
    rcases bit 1 (by decide) with h₁ | h₁ <;>
    rcases bit 2 (by decide) with h₂ | h₂ <;>
    rcases bit 3 (by decide) with h₃ | h₃ <;>
    rw [h₀,h₁,h₂,h₃] <;> rw [h₁,h₂,h₃] at gate <;>
    revert gate <;> decide


/-- The exported linear equation fixes a column after selector specialization. -/
theorem fixedValue {w : circuit.Assignment} (c : Nat) (v : F)
    (h : (⟨k 1, ⟨-v, [(c, 1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    circuit.env w c = v := by
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm] using h

private theorem flagValue {w : circuit.Assignment} (c : Nat) (v : F)
    (h : (⟨⟨v, [(c, -1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    circuit.env w c = v := by
  apply Eq.symm
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg] using h

theorem pushHead {w} (sel : Selected .pushEffectHandlerFrame w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_ARENA_LEN_AFTER") := by
  apply wordEq
  exact exported sel sat 5 rows5

theorem addScope {w} (sel : Selected .addEffectHandler w) (sat : circuit.Sat w) :
    0 < word w (column "COL_EFFECT_DEPTH_BEFORE") ∧
    circuit.env w (column "COL_EFFECT_REGISTERED") = 1 ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") := by
  refine ⟨nonzero (inv := column "COL_EFFECT_DEPTH_INVERSE") ?_, flagValue _ _ ?_, wordEq _ _ ?_⟩
  all_goals exact exported sel sat 5 rows5

theorem raiseFrame {w} (sel : Selected .raiseEffect w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CALL_STACK_PUSH") = 1 ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = 14 ∧
    word w (column "COL_CALL_TARGET") = word w (column "COL_CURR_BEFORE") := by
  refine ⟨flagValue _ _ ?_, fixedValue _ _ ?_, wordEq _ _ ?_⟩
  · exact exported sel sat 2 rows2
  · exact exported sel sat 3 rows3
  · exact exported sel sat 3 rows3

theorem skipScope {w} (sel : Selected .skipEffectHandler w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_EFFECT_REGISTERED") = 0 ∧
    circuit.env w (column "COL_EFFECT_SCOPE_READ") = 1 ∧
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 14 ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = 14 := by
  refine ⟨flagValue _ _ ?_, flagValue _ _ ?_, fixedValue _ _ ?_, fixedValue _ _ ?_⟩
  · exact exported sel sat 5 rows5
  · exact exported sel sat 5 rows5
  all_goals exact exported sel sat 3 rows3

theorem enterScope {w} (sel : Selected .enterEffectHandler w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_EFFECT_REGISTERED") = 1 ∧
    circuit.env w (column "COL_EFFECT_SCOPE_READ") = 1 ∧
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 14 ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = 4 ∧
    circuit.env w (column "COL_EFFECT_DEPTH_AFTER") = 0 := by
  refine ⟨flagValue _ _ ?_, flagValue _ _ ?_, fixedValue _ _ ?_, fixedValue _ _ ?_, ?_⟩
  · exact exported sel sat 5 rows5
  · exact exported sel sat 5 rows5
  · exact exported sel sat 3 rows3
  · exact exported sel sat 3 rows3
  · have h : (⟨k 1, varLC (column "COL_EFFECT_DEPTH_AFTER"), k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
      exported sel sat 5 rows5
    simpa [Row.holds_bilinear, varLC, lc, k, Lin.eval] using h

private theorem arenaBound {w} (sat : circuit.Sat w) : (circuit.env w (column "COL_EFFECT_ARENA_LEN_BEFORE")).val < 2^32 := by
  let c := column "COL_EFFECT_ARENA_LEN_BEFORE"
  let ts := termsFor rows91 "COL_EFFECT_ARENA_LEN_BEFORE" c
  apply bounded w sat c 32 ts (fromChunk _ rfl 91 (chunk := rows91) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows90.map TaggedRow.row ∨ bitRow t.1 ∈ rows91.map TaggedRow.row := by decide
    intro t ht
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 90 rfl h
    · exact fromChunk _ rfl 91 rfl h
  · decide

private theorem depthBound {w} (sat : circuit.Sat w) : (circuit.env w (column "COL_EFFECT_DEPTH_BEFORE")).val < 2^32 := by
  let c := column "COL_EFFECT_DEPTH_BEFORE"
  let ts := termsFor rows90 "COL_EFFECT_DEPTH_BEFORE" c
  apply bounded w sat c 32 ts (fromChunk _ rfl 90 (chunk := rows90) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows89.map TaggedRow.row ∨ bitRow t.1 ∈ rows90.map TaggedRow.row := by decide
    intro t ht
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 89 rfl h
    · exact fromChunk _ rfl 90 rfl h
  · decide

theorem stackBound {w} (sat : circuit.Sat w) : (circuit.env w (column "COL_CALL_SP_BEFORE")).val < 2^32 := by
  let c := column "COL_CALL_SP_BEFORE"
  let ts := termsFor rows86 "COL_CALL_SP_BEFORE" c
  apply bounded w sat c 32 ts (fromChunk _ rfl 86 (chunk := rows86) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows85.map TaggedRow.row ∨ bitRow t.1 ∈ rows86.map TaggedRow.row := by decide
    intro t ht
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 85 rfl h
    · exact fromChunk _ rfl 86 rfl h
  · decide

theorem frameBound {w} (sat : circuit.Sat w) : (circuit.env w (column "COL_EFFECT_FRAME_ID")).val < 2^32 := by
  let c := column "COL_EFFECT_FRAME_ID"
  let ts := termsFor rows53 "COL_EFFECT_FRAME_ID" c
  apply bounded w sat c 32 ts (fromChunk _ rfl 53 (chunk := rows53) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows53.map TaggedRow.row := by decide
    intro t ht
    exact fromChunk _ rfl 53 rfl (bits t ht)
  · decide

theorem incWord {w : circuit.Assignment} {a b : Nat}
    (bound : (circuit.env w b).val < 2^32) (eqn : circuit.env w a = circuit.env w b + 1) :
    word w a = word w b + 1 := by
  unfold word
  rw [eqn]
  simp only [Fin.val_add]
  change (((_ + 1) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

theorem incEq {w : circuit.Assignment} {a b : Nat}
    (h : (⟨k 1, ⟨-1, [(a,1),(b,-1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    circuit.env w a = circuit.env w b + 1 := by
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h

theorem pushDepth {w} (sel : Selected .pushEffectHandlerFrame w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") + 1 := by
  apply incWord (depthBound sat) (incEq ?_)
  exact exported sel sat 5 rows5

theorem pushArena {w} (sel : Selected .pushEffectHandlerFrame w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_ARENA_LEN_AFTER") = word w (column "COL_EFFECT_ARENA_LEN_BEFORE") + 1 := by
  apply incWord (arenaBound sat)
  apply incEq
  let d := (⟨-1, [(column "COL_EFFECT_ARENA_LEN_AFTER",1),(column "COL_EFFECT_ARENA_LEN_BEFORE",-1)]⟩ : Lin Params.v1Modulus)
  have h : (⟨d, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 5 rows5
  simpa only [Row.holds_bilinear, mul_comm] using h

theorem pushStack {op w} (pushes : op.pushes = true) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_SP_AFTER") = word w (column "COL_CALL_SP_BEFORE") + 1 := by
  apply incWord (stackBound sat) (incEq ?_)
  cases op <;> first | exact absurd pushes (by decide) | exact exported sel sat 2 rows2

/-- Integer evaluation agrees with field evaluation for these short binary decompositions. -/
theorem bitSum (env : Nat → F) (ts : List (Nat × F))
    (bits : ∀ t ∈ ts, env t.1 = 0 ∨ env t.1 = 1)
    (small : (ts.map (fun t => t.2.val)).sum < Params.v1Modulus) :
    ((ts.map (fun t => t.2 * env t.1)).sum : F).val = (ts.map (fun t => t.2.val * (env t.1).val)).sum := by
  induction ts with
  | nil => rfl
  | cons t ts ih =>
    simp only [List.map_cons, List.sum_cons] at small ⊢
    have bt := fun x (hx : x ∈ ts) => bits x (List.mem_cons_of_mem _ hx)
    have tail := sum_bound env ts bt
    have ih' := ih bt (by omega)
    rcases bits t List.mem_cons_self with h | h <;> rw [h] <;>
      simp only [mul_zero, zero_add, Fin.val_zero, mul_one, show (1 : F).val = 1 by rfl]
    · exact ih'
    · rw [Fin.val_add, Nat.mod_eq_of_lt (by omega), ih']

private def owner := column "COL_EVENT_OWNER"
private def ownerTerms := termsFor rows50 "COL_EVENT_OWNER" owner
private def ownerBit (n : Nat) := ownerTerms[n]!.1

/-- Bit 1 of the event owner distinguishes token invocations. -/
private theorem ownerNotToken {w} (sat : circuit.Sat w) (hi : circuit.env w (ownerBit 1) = 0) :
    ∀ i : Int, word w owner ≠ 4*i+2 := by
  have bits : ∀ t ∈ ownerTerms, bitRow t.1 ∈ rows49.map TaggedRow.row ∨ bitRow t.1 ∈ rows50.map TaggedRow.row := by decide
  have bt (t) (ht : t ∈ ownerTerms) := bit_of_row w sat t.1 (by
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 49 rfl h
    · exact fromChunk _ rfl 50 rfl h)
  have mem : (⟨lc ownerTerms, varLC one, varLC owner, 0⟩ : Row Params.v1Modulus) ∈ rows50.map TaggedRow.row := by decide
  have eqn := sat.2 _ (fromChunk _ rfl 50 rfl mem)
  have hone : circuit.env w one = 1 := sat.1
  simp [Row.holds_bilinear, lc, varLC, Lin.eval, hone] at eqn
  have bv := bitSum (circuit.env w) ownerTerms bt (by decide)
  rw [eqn] at bv
  let rest := ownerTerms.drop 2
  have parts : ownerTerms = (ownerBit 0,1) :: (ownerBit 1,2) :: rest := by decide
  have lo := bt (ownerBit 0,1) (parts ▸ List.mem_cons_self)
  have divs : ∀ t ∈ rest, 4 ∣ t.2.val := by decide
  have dvd : 4 ∣ (rest.map fun t => t.2.val * (circuit.env w t.1).val).sum := by
    apply List.dvd_sum
    intro n hn
    obtain ⟨t, ht, rfl⟩ := List.mem_map.mp hn
    exact dvd_mul_of_dvd_left (divs t ht) _
  rw [parts] at bv
  simp only [List.map_cons, List.sum_cons, hi, Fin.val_zero, Nat.mul_zero, Nat.zero_add] at bv
  change circuit.env w (ownerBit 0) = 0 ∨ circuit.env w (ownerBit 0) = 1 at lo
  obtain ⟨q, hq⟩ := dvd
  unfold word
  rcases lo with h | h <;> rw [h] at bv <;>
    simp only [show (1 : F).val = 1 by rfl, Fin.val_zero, Nat.one_mul, Nat.zero_add] at bv <;> rw [hq] at bv <;> omega

theorem eventOwnerNotToken {op w}
    (which : op = .pushEffectHandlerFrame ∨ op = .raiseEffect ∨ op = .exitEffectHandler ∨ op = .receiveCallResult ∨
      op = .receiveNewResourceHandle ∨ op = .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) :
    ∀ i : Int, word w (column "COL_CURR_BEFORE") ≠ 4*i+2 := by
  have ownerEq : word w owner = word w (column "COL_CURR_BEFORE") :=
    wordEq _ _ (by rcases which with rfl | rfl | rfl | rfl | rfl | rfl <;> exact exported sel sat 1 rows1)
  rw [← ownerEq]
  apply ownerNotToken sat
  let e := circuit.env w
  have active : e (column "COL_EVENT_ACTIVE") = 1 := flagValue _ _ (by rcases which with rfl | rfl | rfl | rfl | rfl | rfl <;> exact exported sel sat 0 rows0)
  have loads : (⟨lc [(column "COL_TOKEN_LOAD",-1),(column "COL_UTXO_LOAD",-1)], k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds e :=
    by rcases which with rfl | rfl | rfl | rfl | rfl | rfl <;> exact exported sel sat 1 rows1
  have boolLoad (c : Nat) (h : bitRow c ∈ rows49.map TaggedRow.row) := bit_of_row w sat c (fromChunk _ rfl 49 rfl h)
  have tl := boolLoad (column "COL_TOKEN_LOAD") (by decide)
  have ul := boolLoad (column "COL_UTXO_LOAD") (by decide)
  change e _ = 0 ∨ e _ = 1 at tl ul
  have off : e (column "COL_TOKEN_LOAD") = 0 := by
    rcases tl with t | t
    · exact t
    · exfalso
      rcases ul with u | u <;> simp [Row.holds_bilinear, lc, k, Lin.eval, t, u] at loads <;> revert loads <;> decide
  have forbid : (⟨varLC (column "COL_TOKEN_EVENT"), ⟨1, [(column "COL_TOKEN_LOAD",-1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds e :=
    by rcases which with rfl | rfl | rfl | rfl | rfl | rfl <;> exact exported sel sat 2 rows2
  have tag : (⟨varLC (column "COL_EVENT_ACTIVE"), varLC (ownerBit 1), varLC (column "COL_TOKEN_EVENT"), 0⟩ : Row Params.v1Modulus).Holds e :=
    by rcases which with rfl | rfl | rfl | rfl | rfl | rfl <;> exact exported sel sat 2 rows2
  simp [Row.holds_bilinear, varLC, lc, k, Lin.eval, off] at forbid
  simpa [Row.holds_bilinear, varLC, lc, Lin.eval, active, forbid] using tag

theorem arenaStable {op w} (other : op ≠ .pushEffectHandlerFrame) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_ARENA_LEN_AFTER") = word w (column "COL_EFFECT_ARENA_LEN_BEFORE") := by
  apply wordEq
  have h : (⟨delta (column "COL_EFFECT_ARENA_LEN_AFTER") (column "COL_EFFECT_ARENA_LEN_BEFORE"), k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> (try contradiction) <;> exact exported sel sat 5 rows5
  simpa only [Row.holds_bilinear, mul_comm] using h

theorem raisePhase {w} (sel : Selected .raiseEffect w) (sat : circuit.Sat w) :
    word w phaseBefore = 0 ∨ word w phaseBefore = 1 ∨ word w phaseBefore = 4 ∨ word w phaseBefore = 5 := by
  have gate : (⟨k 1, lc [(phaseBit 1,1),(phaseBit 3,1)], k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 3 rows3
  have packed : (⟨lc [(phaseBit 0,1),(phaseBit 1,2),(phaseBit 2,4),(phaseBit 3,8)], k 1, varLC phaseBefore, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 85 rows85
  simp [Row.holds_bilinear, lc, k, varLC, Lin.eval] at gate packed
  unfold word
  rw [← packed]
  have bit (i : Nat) (h : bitRow (phaseBit i) ∈ rows85.map TaggedRow.row) :=
    bit_of_row w sat _ (fromChunk _ rfl 85 rfl h)
  rcases bit 0 (by decide) with h₀ | h₀ <;>
    rcases bit 1 (by decide) with h₁ | h₁ <;>
    rcases bit 2 (by decide) with h₂ | h₂ <;>
    rcases bit 3 (by decide) with h₃ | h₃ <;>
    rw [h₀,h₁,h₂,h₃] <;> rw [h₁,h₃] at gate <;> revert gate <;> decide

theorem transferTarget {op w}
    (which : Opcode.transfers op = true)
    (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CURR_AFTER") = word w (column "COL_CALL_TARGET") := by
  have h : (⟨k 1, delta (column "COL_CALL_TARGET") (column "COL_CURR_BEFORE"),
      delta (column "COL_CURR_AFTER") (column "COL_CURR_BEFORE"), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> first | exact absurd which (by decide) | exact exported sel sat 1 rows1
  simp [Row.holds_bilinear, delta, lc, k, Lin.eval] at h
  exact congrArg (fun x : F => (x.val : Int)) h.symm

theorem raiseHeadDepth {w} (sel : Selected .raiseEffect w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  constructor <;> apply wordEq <;> exact exported sel sat 5 rows5

theorem lookupOn {op w} (which : op = .addEffectHandler ∨ op = .raiseEffect ∨ op = .enterEffectHandler ∨ op = .skipEffectHandler)
    (sel : Selected op w) (sat : circuit.Sat w) : circuit.env w (column "COL_METHOD_LOOKUP") = 1 := by
  apply fixedValue
  have h : (⟨⟨-1, [(column "COL_METHOD_LOOKUP",1)]⟩, k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with rfl | rfl | rfl | rfl <;> exact exported sel sat 1 rows1
  simpa only [Row.holds_bilinear, mul_comm] using h

/-- Which opcode drives each call-stack gate: raise and a constructor call push, a search step,
constructor entry, handler exit or return peeks at the top frame, and a receiving opcode pops it. -/
theorem stackGates {op w} (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CALL_STACK_PUSH") = (if op.pushes then 1 else 0) ∧
    circuit.env w (column "COL_CALL_STACK_TOP") =
      (if op = .skipEffectHandler ∨ op = .enterEffectHandler ∨ op = .exitEffectHandler ∨ op = .returnCall ∨ op = .enterConstructor ∨ op = .enterMint ∨ op = .enterAttach ∨ op = .enterCall then 1
        else 0) ∧
    circuit.env w (column "COL_CALL_STACK_POP") = (if op = .resumeEffect ∨ op = .receiveCallResult ∨ op = .receiveNewResourceHandle then 1 else 0) := by
  constructor
  · apply flagValue; cases op <;> exact exported sel sat 2 rows2
  constructor
  · apply flagValue; cases op <;> exact exported sel sat 2 rows2
  · apply flagValue; cases op <;> exact exported sel sat 2 rows2

theorem pushGate {op w} (pushes : op.pushes = true) (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CALL_STACK_PUSH") = 1 := by
  simpa [pushes] using (stackGates sel sat).1

/-- A push writes its frame at the stack pointer. -/
theorem writeFrameAddress {op w} (pushes : op.pushes = true) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_STACK_FRAME") = word w (column "COL_CALL_SP_BEFORE") := by
  have h : (⟨lc [(column "COL_CALL_STACK_FRAME",1), (column "COL_CALL_SP_BEFORE",-1),
      (column "COL_CALL_STACK_TOP",1),(column "COL_CALL_STACK_POP",1)], k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> first | exact absurd pushes (by decide) | exact exported sel sat 2 rows2
  obtain ⟨_,top,pop⟩ := stackGates sel sat
  replace top : circuit.env w (column "COL_CALL_STACK_TOP") = 0 := by
    rw [top]; cases op <;> first | exact absurd pushes (by decide) | decide
  replace pop : circuit.env w (column "COL_CALL_STACK_POP") = 0 := by
    rw [pop]; cases op <;> first | exact absurd pushes (by decide) | decide
  have res : circuit.env w (column "COL_CALL_STACK_FRAME") = circuit.env w (column "COL_CALL_SP_BEFORE") := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, lc, k, Lin.eval, top, pop, sub_eq_add_neg] using h
  exact congrArg (fun x : F => (x.val : Int)) res

/-- The two opcodes that receive a result and pop the frame it was waiting in. -/
def Opcode.takesResult : Opcode → Bool
  | .resumeEffect | .receiveCallResult => true
  | _ => false

def Opcode.receives : Opcode → Bool
  | .resumeEffect | .receiveCallResult | .receiveNewResourceHandle => true
  | _ => false

/-- The opcodes that address the top frame of the call stack. -/
def Opcode.readsFrame : Opcode → Bool
  | .skipEffectHandler | .enterEffectHandler | .exitEffectHandler | .resumeEffect | .receiveCallResult
  | .returnCall | .enterConstructor | .enterMint | .enterAttach | .enterCall | .receiveNewResourceHandle => true
  | _ => false

theorem readFrameAddress {op w} (reads : op.readsFrame = true)
    (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_STACK_FRAME") = word w (column "COL_CALL_SP_BEFORE") - 1 := by
  have h : (⟨lc [(column "COL_CALL_STACK_FRAME",1), (column "COL_CALL_SP_BEFORE",-1),
      (column "COL_CALL_STACK_TOP",1),(column "COL_CALL_STACK_POP",1)], k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> first | exact absurd reads (by decide) | exact exported sel sat 2 rows2
  obtain ⟨_,top,pop⟩ := stackGates sel sat
  have one : circuit.env w (column "COL_CALL_STACK_TOP") + circuit.env w (column "COL_CALL_STACK_POP") = 1 := by
    rw [top, pop]
    cases op <;> first | exact absurd reads (by decide) | decide
  have succ : circuit.env w (column "COL_CALL_STACK_FRAME") + 1 = circuit.env w (column "COL_CALL_SP_BEFORE") := by
    rw [← one]
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, lc, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h
  have vals := congrArg Fin.val succ
  have pos := rowStackPositive sel sat (by cases op <;> first | rfl | exact absurd reads (by decide))
  have bound := (circuit.env w (column "COL_CALL_STACK_FRAME")).isLt
  simp only [Fin.val_add, show (1 : F).val = 1 by rfl] at vals
  unfold word Params.v1Modulus at *
  omega

/-- Only the pushing and the receiving opcodes move the stack pointer among the supported opcodes. -/
theorem stackStable {op w} (which : op.pushes = false ∧ op.receives = false)
    (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_SP_AFTER") = word w (column "COL_CALL_SP_BEFORE") := by
  apply wordEq
  cases op <;> (try solve | simp [Opcode.receives, Opcode.pushes] at which) <;> exact exported sel sat 2 rows2

/-- A search step inspects an allocated candidate: the encoded head is nonzero. -/
theorem searchHeadPositive {op w} (which : op = .skipEffectHandler ∨ op = .enterEffectHandler)
    (sel : Selected op w) (sat : circuit.Sat w) : 0 < word w (column "COL_EFFECT_HEAD_BEFORE") := by
  apply nonzero (inv := column "COL_EFFECT_HEAD_INVERSE")
  rcases which with rfl | rfl <;> exact exported sel sat 5 rows5

theorem skipDepth {w} (sel : Selected .skipEffectHandler w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  apply wordEq; exact exported sel sat 5 rows5

private theorem unitValue {w : circuit.Assignment} (c : Nat)
    (h : (⟨k 1, varLC c, k 1, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) : circuit.env w c = 1 := by
  simpa [Row.holds_bilinear, varLC, lc, k, Lin.eval] using h

theorem zeroValue {w : circuit.Assignment} (c : Nat)
    (h : (⟨k 1, varLC c, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) : circuit.env w c = 0 := by
  simpa [Row.holds_bilinear, varLC, lc, k, Lin.eval] using h

/-- Every frame this opcode set touches is an effect frame: raise writes the flag, the others read it. -/
theorem effectFrame {op w}
    (which : op = .raiseEffect ∨ op = .exitEffectHandler ∨ op = .resumeEffect)
    (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CALL_FRAME_IS_EFFECT") = 1 := by
  apply unitValue
  rcases which with rfl | rfl | rfl <;> exact exported sel sat 1 rows1

/-- An effect frame is not a constructor call: raise writes a clear constructor flag. -/
theorem raisePlain {w} (sel : Selected .raiseEffect w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CALL_FRAME_CONSTRUCTOR") = 0 :=
  zeroValue _ (exported sel sat 1 rows1)

private theorem gated {w : circuit.Assignment} (g a b : Nat) (on : circuit.env w g = 1)
    (h : (⟨varLC g, delta a b, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) : word w a = word w b := by
  apply wordEq
  simpa [Row.holds_bilinear, varLC, lc, k, delta, Lin.eval, on] using h

/-- A push saves the caller's phase and effect context in the new frame. -/
theorem pushSaves {op w} (pushes : op.pushes = true) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_FRAME_SAVED_PHASE") = word w (column "COL_CURR_PHASE_BEFORE") ∧
    word w (column "COL_CALL_FRAME_SAVED_EFFECT_HEAD") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_CALL_FRAME_SAVED_EFFECT_DEPTH") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  have push := pushGate pushes sel sat
  refine ⟨gated _ _ _ push ?_, gated _ _ _ push ?_, gated _ _ _ push ?_⟩ <;>
    cases op <;> first | exact absurd pushes (by decide) | exact exported sel sat 5 rows5

/-- Handler exit requires a balanced handler body and restores the context saved in the frame. -/
theorem exitScope {w} (sel : Selected .exitEffectHandler w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 4 ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = 15 ∧
    circuit.env w (column "COL_EFFECT_DEPTH_BEFORE") = 0 ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_CALL_FRAME_SAVED_EFFECT_HEAD") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_CALL_FRAME_SAVED_EFFECT_DEPTH") := by
  refine ⟨fixedValue _ _ ?_, fixedValue _ _ ?_, zeroValue _ ?_, wordEq _ _ ?_, wordEq _ _ ?_⟩
  · exact exported sel sat 3 rows3
  · exact exported sel sat 3 rows3
  all_goals exact exported sel sat 5 rows5

/-- Each receiving opcode runs in its own pending phase. A call result is received by the
frame's caller itself. -/
theorem resumePhase {w} (sel : Selected .resumeEffect w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 15 := by
  apply fixedValue; exact exported sel sat 3 rows3

theorem receivePhase {w} (sel : Selected .receiveCallResult w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 8 ∧
    word w (column "COL_CALL_TARGET") = word w (column "COL_CURR_BEFORE") := by
  refine ⟨fixedValue _ _ ?_, wordEq _ _ ?_⟩ <;>
    exact exported sel sat 3 rows3

theorem handlePhase {w} (sel : Selected .receiveNewResourceHandle w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 9 ∧
    word w (column "COL_CALL_TARGET") = word w (column "COL_CURR_BEFORE") ∧
    word w (column "COL_RESOURCE_RESOLVER_ADDR_CID") = word w (column "COL_CURR_BEFORE") := by
  refine ⟨fixedValue _ _ ?_, wordEq _ _ ?_, wordEq _ _ ?_⟩ <;> exact exported sel sat 2 rows2

/-- Receiving restores the saved phase and keeps the effect context. -/
theorem receiveFrame {op w} (receives : op.receives = true) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CURR_PHASE_AFTER") = word w (column "COL_CALL_FRAME_SAVED_PHASE") ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  refine ⟨wordEq _ _ ?_, wordEq _ _ ?_, wordEq _ _ ?_⟩ <;>
    cases op <;> first | exact absurd receives (by decide) | exact exported sel sat 3 rows3 |
      exact exported sel sat 2 rows2 | exact exported sel sat 5 rows5

theorem receiveStack {op w} (receives : op.receives = true) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_SP_AFTER") = word w (column "COL_CALL_SP_BEFORE") - 1 := by
  have h : (⟨k 1, ⟨1, [(column "COL_CALL_SP_AFTER",1),(column "COL_CALL_SP_BEFORE",-1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> first | exact absurd receives (by decide) | exact exported sel sat 2 rows2
  have succ : circuit.env w (column "COL_CALL_SP_AFTER") + 1 = circuit.env w (column "COL_CALL_SP_BEFORE") := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h
  have vals := congrArg Fin.val succ
  have pos := rowStackPositive sel sat (by cases op <;> first | rfl | exact absurd receives (by decide))
  have bound := (circuit.env w (column "COL_CALL_SP_AFTER")).isLt
  simp only [Fin.val_add, show (1 : F).val = 1 by rfl] at vals
  unfold word Params.v1Modulus at *
  omega

/-- A handler exit and a return hand their result to the pending-value registers. -/
theorem exitResult {op w} (which : op = .exitEffectHandler ∨ op = .returnCall) (sel : Selected op w)
    (sat : circuit.Sat w) (i : Fin 4) :
    word w (column "COL_PENDING_VALUE_AFTER" i) = word w (column "COL_RESULT_ROOT" i) := by
  apply wordEq
  rcases which with rfl | rfl <;> fin_cases i <;>
    first | exact exported sel sat 3 rows3 | exact exported sel sat 4 rows4

/-- The receiver must report the result left in the pending-value registers. -/
theorem receiveResult {op w} (receives : op.takesResult = true) (sel : Selected op w) (sat : circuit.Sat w) (i : Fin 4) :
    word w (column "COL_RESULT_ROOT" i) = word w (column "COL_PENDING_VALUE_BEFORE" i) := by
  apply wordEq
  cases op <;> first | exact absurd receives (by decide) |
    (fin_cases i <;> exact exported sel sat 5 rows5)

private def currBefore := column "COL_CURR_BEFORE"
private def currTerms := termsFor rows51 "COL_CURR_BEFORE" currBefore
private def currBit (n : Nat) := currTerms[n]!.1

/-- Recover the low two kind bits of a packed coroutine ID over the integers. -/
theorem packedKind {w : circuit.Assignment} {c loBit hiBit : Nat} (ts : List (Nat × F))
    (bt : ∀ t ∈ ts, circuit.env w t.1 = 0 ∨ circuit.env w t.1 = 1)
    (small : (ts.map (fun t => t.2.val)).sum < Params.v1Modulus)
    (parts : ts = (loBit,1) :: (hiBit,2) :: ts.drop 2)
    (divs : ∀ t ∈ ts.drop 2, 4 ∣ t.2.val)
    (sat : circuit.Sat w)
    (eqn : (⟨lc ts, varLC one, varLC c, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w)) :
    (circuit.env w loBit = 0 ∨ circuit.env w loBit = 1) ∧
    (circuit.env w hiBit = 0 ∨ circuit.env w hiBit = 1) ∧
    ∃ q : Nat, (circuit.env w c).val =
      (circuit.env w loBit).val + 2 * (circuit.env w hiBit).val + 4 * q := by
  have hone : circuit.env w one = 1 := sat.1
  simp [Row.holds_bilinear, lc, varLC, Lin.eval, hone] at eqn
  have bv := bitSum (circuit.env w) ts bt small
  rw [eqn] at bv
  let rest := ts.drop 2
  have lo := bt (loBit,1) (parts ▸ List.mem_cons_self)
  have hi := bt (hiBit,2) (parts ▸ List.mem_cons_of_mem _ List.mem_cons_self)
  have dvd : 4 ∣ (rest.map fun t => t.2.val * (circuit.env w t.1).val).sum := by
    apply List.dvd_sum
    intro n hn
    obtain ⟨t, ht, rfl⟩ := List.mem_map.mp hn
    exact dvd_mul_of_dvd_left (divs t ht) _
  rw [parts] at bv
  simp only [List.map_cons, List.sum_cons] at bv
  obtain ⟨q, hq⟩ := dvd
  refine ⟨lo, hi, q, ?_⟩
  rw [hq] at bv
  simp only [show (1 : F).val = 1 by rfl, show (2 : F).val = 2 by rfl] at bv
  omega

/-- The current coroutine's packed identifier: its two kind bits, then four times its index. -/
private theorem currKind {w} (sat : circuit.Sat w) :
    (circuit.env w (currBit 0) = 0 ∨ circuit.env w (currBit 0) = 1) ∧
    (circuit.env w (currBit 1) = 0 ∨ circuit.env w (currBit 1) = 1) ∧
    ∃ q : Nat, (circuit.env w currBefore).val =
      (circuit.env w (currBit 0)).val + 2 * (circuit.env w (currBit 1)).val + 4 * q := by
  have bt (t) (ht : t ∈ currTerms) := bit_of_row w sat t.1
    (fromChunk _ rfl 51 rfl ((by decide : ∀ t ∈ currTerms, bitRow t.1 ∈ rows51.map TaggedRow.row) t ht))
  have mem : (⟨lc currTerms, varLC one, varLC currBefore, 0⟩ : Row Params.v1Modulus) ∈ rows51.map TaggedRow.row := by decide
  have eqn := sat.2 _ (fromChunk _ rfl 51 rfl mem)
  exact packedKind currTerms bt (by decide) (by decide) (by decide) sat eqn

/-- Bit 1 of the current coroutine is set when it is a token. -/
private theorem tokenBit {w} (sat : circuit.Sat w) {i : Int} (token : word w currBefore = 4*i+2) :
    circuit.env w (currBit 1) = 1 := by
  obtain ⟨lo, hi, q, eq⟩ := currKind sat
  unfold word at token
  rcases hi with h | h
  · exfalso
    rcases lo with l | l <;> rw [h, l] at eq <;>
      simp only [show (1 : F).val = 1 by rfl, Fin.val_zero] at eq <;> omega
  · exact h

private theorem scaledZero {c x : F} (nonzero : c ≠ 0) (h : c * x = 0) : x = 0 := by
  let : Fact (Nat.Prime Params.v1Modulus) := ⟨Params.v1_prime⟩
  have split (c x : ZMod Params.v1Modulus) (nz : c ≠ 0) (hx : c * x = 0) : x = 0 :=
    (mul_eq_zero.mp hx).resolve_left nz
  exact split _ _ nonzero h

def constructorFlag := column "COL_CALL_FRAME_CONSTRUCTOR"
/-- The constructor flag of the frame is a bit. -/
theorem constructorBit {w} (sat : circuit.Sat w) :
    circuit.env w constructorFlag = 0 ∨ circuit.env w constructorFlag = 1 :=
  bit_of_row w sat _ (fromChunk _ rfl 53 rfl (by decide))

/-- Return and registration both require the high two phase bits to be clear. -/
private theorem lowPhase {op w} (which : op = .returnCall ∨ op = .registerMethod)
    (sel : Selected op w) (sat : circuit.Sat w) :
    word w phaseBefore < 4 ∧ (circuit.env w (phaseBit 0) = 1 →
      word w phaseBefore = 1 ∨ word w phaseBefore = 3) := by
  have gate : (⟨k 1, lc [(phaseBit 2,1),(phaseBit 3,1)], k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    by rcases which with rfl | rfl <;> exact exported sel sat 2 rows2
  have packed : (⟨lc [(phaseBit 0,1),(phaseBit 1,2),(phaseBit 2,4),(phaseBit 3,8)], k 1, varLC phaseBefore, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    by rcases which with rfl | rfl <;> exact exported sel sat 85 rows85
  simp [Row.holds_bilinear, lc, k, varLC, Lin.eval] at gate packed
  unfold word
  rw [← packed]
  have bit (i : Nat) (h : bitRow (phaseBit i) ∈ rows85.map TaggedRow.row) :=
    bit_of_row w sat _ (fromChunk _ rfl 85 rfl h)
  rcases bit 0 (by decide) with h₀ | h₀ <;>
    rcases bit 1 (by decide) with h₁ | h₁ <;>
    rcases bit 2 (by decide) with h₂ | h₂ <;>
    rcases bit 3 (by decide) with h₃ | h₃ <;>
    simp only [h₀,h₁,h₂,h₃] <;> rw [h₂,h₃] at gate <;> revert gate <;> decide

/-- A return runs in a phase with phase bits 2 and 3 clear, with no scope of its own open, on a
frame that is not an effect frame. -/
theorem returnScope {w} (sel : Selected .returnCall w) (sat : circuit.Sat w) :
    word w phaseBefore < 4 ∧ circuit.env w (column "COL_EFFECT_DEPTH_BEFORE") = 0 ∧
    circuit.env w (column "COL_CALL_FRAME_IS_EFFECT") = 0 := by
  exact ⟨(lowPhase (Or.inl rfl) sel sat).1, zeroValue _ (exported sel sat 5 rows5),
    zeroValue _ (exported sel sat 1 rows1)⟩

/-- Registration starts in a constructor or continues a registration sequence. -/
theorem registerPhase {w} (sel : Selected .registerMethod w) (sat : circuit.Sat w) :
    (word w phaseBefore = 1 ∨ word w phaseBefore = 3) ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = 3 ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") :=
  ⟨(lowPhase (Or.inr rfl) sel sat).2 (fixedValue _ _ (exported sel sat 2 rows2)),
    fixedValue _ _ (exported sel sat 2 rows2), wordEq _ _ (exported sel sat 5 rows5),
    wordEq _ _ (exported sel sat 5 rows5)⟩

/-- A return keeps the head and restores the local depth the frame saved. -/
theorem returnContext {w} (sel : Selected .returnCall w) (sat : circuit.Sat w) :
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_CALL_FRAME_SAVED_EFFECT_DEPTH") := by
  refine ⟨wordEq _ _ ?_, wordEq _ _ ?_⟩ <;> exact exported sel sat 5 rows5

/-- A return from a constructor or from a token carries the unit result. -/
theorem returnUnit {w} (sel : Selected .returnCall w) (sat : circuit.Sat w)
    (special : (∃ i : Int, word w (column "COL_CURR_BEFORE") = 4*i+2) ∨ circuit.env w constructorFlag = 1)
    (i : Fin 4) : word w (column "COL_RESULT_ROOT" i) = 0 := by
  have weight : (⟨k 1, lc [(currBit 1,1),(constructorFlag,1)],
      varLC (column "COL_UNIT_RETURN_WEIGHT"), 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 3 rows3
  have scaled : (⟨varLC (column "COL_UNIT_RETURN_WEIGHT"), varLC (column "COL_RESULT_ROOT" i), lc [], 0⟩ : Row Params.v1Modulus).Holds
      (circuit.env w) := sat.2 _ (fromChunk _ rfl 3 rfl (by fin_cases i <;> decide))
  simp [Row.holds_bilinear, varLC, lc, k, Lin.eval] at weight scaled
  rw [← weight] at scaled
  have token := bit_of_row w sat (currBit 1) (fromChunk _ rfl 51 rfl (by decide))
  have ctor := constructorBit sat
  have nonzero : circuit.env w (currBit 1) + circuit.env w constructorFlag ≠ 0 := by
    rcases special with ⟨j, isToken⟩ | isCtor
    · rw [tokenBit sat isToken]
      rcases ctor with c | c <;> rw [c] <;> decide
    · rw [isCtor]
      rcases token with t | t <;> rw [t] <;> decide
  have zero := scaledZero nonzero scaled
  unfold word
  rw [zero]; rfl

private theorem solvePhase (x c : ZMod Params.v1Modulus) (h : -8 + (x + -c) = 0) : x = 8 + c :=
  calc x = (-8 + (x + -c)) + (8 + c) := by ring
    _ = 8 + c := by rw [h, zero_add]

/-- A return leaves its frame for the receiver, in the pending phase of a method call or of a
constructor. -/
theorem returnPhase {w} (sel : Selected .returnCall w) (sat : circuit.Sat w) :
    (circuit.env w constructorFlag = 0 → word w (column "COL_CURR_PHASE_AFTER") = 8) ∧
    (circuit.env w constructorFlag = 1 → word w (column "COL_CURR_PHASE_AFTER") = 9) := by
  have phaseRow : (⟨k 1, ⟨-8, [(column "COL_CURR_PHASE_AFTER",1),(constructorFlag,-1)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds
      (circuit.env w) := exported sel sat 3 rows3
  simp [Row.holds_bilinear, k, Lin.eval] at phaseRow
  have phase : circuit.env w (column "COL_CURR_PHASE_AFTER") = 8 + circuit.env w constructorFlag :=
    solvePhase _ _ phaseRow
  constructor <;> intro flag <;> rw [flag] at phase <;> unfold word <;> rw [phase] <;> rfl

theorem loadBitsOff {w : circuit.Assignment}
    (sat : circuit.Sat w)
    (loads : (⟨lc [(column "COL_TOKEN_LOAD",-1),(column "COL_UTXO_LOAD",-1)], k 1, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w)) :
    circuit.env w (column "COL_UTXO_LOAD") = 0 ∧ circuit.env w (column "COL_TOKEN_LOAD") = 0 := by
  let e := circuit.env w
  change Row.Holds _ e at loads
  have boolLoad (c : Nat) (h : bitRow c ∈ rows49.map TaggedRow.row) := bit_of_row w sat c (fromChunk _ rfl 49 rfl h)
  have tl := boolLoad (column "COL_TOKEN_LOAD") (by decide)
  have ul := boolLoad (column "COL_UTXO_LOAD") (by decide)
  change e _ = 0 ∨ e _ = 1 at tl ul
  rcases ul with u | u <;> rcases tl with t | t
  · exact ⟨u,t⟩
  all_goals
    exfalso
    simp [Row.holds_bilinear, lc, k, Lin.eval, t, u] at loads
    revert loads
    decide

theorem loadsOff {op w} (sel : Selected op w) (sat : circuit.Sat w) (other : op ≠ .setStorage) :
    circuit.env w (column "COL_UTXO_LOAD") = 0 ∧ circuit.env w (column "COL_TOKEN_LOAD") = 0 := by
  apply loadBitsOff sat
  cases op <;> first | contradiction | exact exported sel sat 1 rows1

private theorem nextCoordBound {w} (sat : circuit.Sat w) : (circuit.env w (column "COL_NEXT_COORD_ID_BEFORE")).val < 2^32 := by
  let c := column "COL_NEXT_COORD_ID_BEFORE"
  let ts := termsFor rows83 "COL_NEXT_COORD_ID_BEFORE" c
  apply bounded w sat c 32 ts (fromChunk _ rfl 83 (chunk := rows83) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows82.map TaggedRow.row ∨ bitRow t.1 ∈ rows83.map TaggedRow.row := by decide
    intro t ht
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 82 rfl h
    · exact fromChunk _ rfl 83 rfl h
  · decide

theorem nextCoordStable {op w} (other : op ≠ .callCoordinator ∧ op ≠ .beginExecution) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_NEXT_COORD_ID_AFTER") = word w (column "COL_NEXT_COORD_ID_BEFORE") := by
  obtain ⟨notCall, notBegin⟩ := other
  have h : (⟨lc [(column "COL_NEXT_COORD_ID_AFTER",1),(column "COL_NEXT_COORD_ID_BEFORE",-1)],
      k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> (try contradiction) <;> exact exported sel sat 1 rows1
  have eq : circuit.env w (column "COL_NEXT_COORD_ID_AFTER") = circuit.env w (column "COL_NEXT_COORD_ID_BEFORE") := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, lc, k, Lin.eval, sub_eq_add_neg] using h
  exact congrArg (fun x : F => (x.val : Int)) eq

/-- The fresh coordinator ID and its successor fit without wrapping in the field. -/
theorem coordinatorTarget {op w} (which : op = .callCoordinator ∨ op = .beginExecution) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_TARGET") = 4 * word w (column "COL_NEXT_COORD_ID_BEFORE") ∧
    word w (column "COL_NEXT_COORD_ID_AFTER") = word w (column "COL_NEXT_COORD_ID_BEFORE") + 1 := by
  have bound := nextCoordBound sat
  constructor
  · have h : (⟨k 1, lc [(column "COL_CALL_TARGET",1),(column "COL_NEXT_COORD_ID_BEFORE",-4)], k 0, 0⟩ :
        Row Params.v1Modulus).Holds (circuit.env w) := by
      rcases which with rfl | rfl <;> exact exported sel sat 1 rows1
    have eq : circuit.env w (column "COL_CALL_TARGET") = 4 * circuit.env w (column "COL_NEXT_COORD_ID_BEFORE") := by
      apply sub_eq_zero.mp
      simpa [Row.holds_bilinear, lc, k, Lin.eval, sub_eq_add_neg] using h
    unfold word
    rw [eq, Fin.val_mul]
    change (((4 * _) % Params.v1Modulus : Nat) : Int) = _
    unfold Params.v1Modulus
    omega
  · have h : (⟨⟨-1, [(column "COL_NEXT_COORD_ID_AFTER",1),(column "COL_NEXT_COORD_ID_BEFORE",-1)]⟩,
        k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
      rcases which with rfl | rfl <;> exact exported sel sat 1 rows1
    apply incWord bound
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, k, Lin.eval, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h

/-- Entry switches transaction phase and preserves the initial scope registers. -/
theorem beginState {w} (sel : Selected .beginExecution w) (sat : circuit.Sat w) :
    word w (column "COL_TX_PHASE_BEFORE") = 0 ∧ word w (column "COL_TX_PHASE_AFTER") = 1 ∧
    word w (column "COL_LAST_INPUT_HAS_ABI_BEFORE") = 1 ∧ word w (column "COL_CALL_SP_BEFORE") = 0 ∧
    word w (column "COL_CURR_PHASE_AFTER") = 7 ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  exact ⟨congrArg (fun x : F => (x.val : Int)) (fixedValue (column "COL_TX_PHASE_BEFORE") 0 (exported sel sat 0 rows0)),
    congrArg (fun x : F => (x.val : Int)) (fixedValue (column "COL_TX_PHASE_AFTER") 1 (exported sel sat 0 rows0)),
    congrArg (fun x : F => (x.val : Int)) (fixedValue (column "COL_LAST_INPUT_HAS_ABI_BEFORE") 1 (exported sel sat 0 rows0)),
    congrArg (fun x : F => (x.val : Int)) (fixedValue (column "COL_CALL_SP_BEFORE") 0 (exported sel sat 3 rows3)),
    congrArg (fun x : F => (x.val : Int)) (fixedValue (column "COL_CURR_PHASE_AFTER") 7 (exported sel sat 3 rows3)),
    wordEq _ _ (exported sel sat 5 rows5), wordEq _ _ (exported sel sat 5 rows5)⟩

theorem nextUtxoBound {w} (sat : circuit.Sat w) : (circuit.env w (column "COL_NEXT_UTXO_ID_BEFORE")).val < 2^32 := by
  let c := column "COL_NEXT_UTXO_ID_BEFORE"
  let ts := termsFor rows88 "COL_NEXT_UTXO_ID_BEFORE" c
  apply bounded w sat c 32 ts (fromChunk _ rfl 88 (chunk := rows88) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows87.map TaggedRow.row ∨ bitRow t.1 ∈ rows88.map TaggedRow.row := by decide
    intro t ht
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 87 rfl h
    · exact fromChunk _ rfl 88 rfl h
  · decide

/-- Only a UTXO constructor call or storage load moves the UTXO allocator among the supported opcodes. -/
theorem nextUtxoStable {op w} (other : op ≠ .newUtxo ∧ op ≠ .setStorage) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_NEXT_UTXO_ID_AFTER") = word w (column "COL_NEXT_UTXO_ID_BEFORE") := by
  have := other.1
  have h : (⟨lc [(column "COL_NEXT_UTXO_ID_AFTER",1),(column "COL_NEXT_UTXO_ID_BEFORE",-1),(column "COL_UTXO_LOAD",-1)],
      k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> (try contradiction) <;> exact exported sel sat 1 rows1
  have eq : circuit.env w (column "COL_NEXT_UTXO_ID_AFTER") = circuit.env w (column "COL_NEXT_UTXO_ID_BEFORE") := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, lc, k, Lin.eval, (loadsOff sel sat other.2).1, sub_eq_add_neg] using h
  exact congrArg (fun x : F => (x.val : Int)) eq

/-- A constructor call for a UTXO takes the next identifier and advances the allocator. -/
theorem newUtxoAllocates {w} (sel : Selected .newUtxo w) (sat : circuit.Sat w) :
    word w (column "COL_NEXT_UTXO_ID_AFTER") = word w (column "COL_NEXT_UTXO_ID_BEFORE") + 1 := by
  have h : (⟨⟨-1, [(column "COL_NEXT_UTXO_ID_AFTER",1),(column "COL_NEXT_UTXO_ID_BEFORE",-1),(column "COL_UTXO_LOAD",-1)]⟩,
      k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  apply incWord (nextUtxoBound sat)
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, (loadsOff sel sat (by decide)).1, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h

theorem nextTokenBound {w} (sat : circuit.Sat w) : (circuit.env w (column "COL_NEXT_TOKEN_ID_BEFORE")).val < 2^32 := by
  let c := column "COL_NEXT_TOKEN_ID_BEFORE"
  let ts := termsFor rows87 "COL_NEXT_TOKEN_ID_BEFORE" c
  apply bounded w sat c 32 ts (fromChunk _ rfl 87 (chunk := rows87) rfl (by decide))
  · have bits : ∀ t ∈ ts, bitRow t.1 ∈ rows86.map TaggedRow.row ∨ bitRow t.1 ∈ rows87.map TaggedRow.row := by decide
    intro t ht
    rcases bits t ht with h | h
    · exact fromChunk _ rfl 86 rfl h
    · exact fromChunk _ rfl 87 rfl h
  · decide

/-- Only a token constructor call or storage load moves the token allocator among the supported opcodes. -/
theorem nextTokenStable {op w} (other : op ≠ .mint ∧ op ≠ .setStorage) (sel : Selected op w) (sat : circuit.Sat w) :
    word w (column "COL_NEXT_TOKEN_ID_AFTER") = word w (column "COL_NEXT_TOKEN_ID_BEFORE") := by
  have := other.1
  have h : (⟨lc [(column "COL_NEXT_TOKEN_ID_AFTER",1),(column "COL_NEXT_TOKEN_ID_BEFORE",-1),(column "COL_TOKEN_LOAD",-1)],
      k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    cases op <;> (try contradiction) <;> exact exported sel sat 1 rows1
  have eq : circuit.env w (column "COL_NEXT_TOKEN_ID_AFTER") = circuit.env w (column "COL_NEXT_TOKEN_ID_BEFORE") := by
    apply sub_eq_zero.mp
    simpa [Row.holds_bilinear, lc, k, Lin.eval, (loadsOff sel sat other.2).2, sub_eq_add_neg] using h
  exact congrArg (fun x : F => (x.val : Int)) eq

/-- A constructor call for a token takes the next identifier and advances the allocator. -/
theorem mintAllocates {w} (sel : Selected .mint w) (sat : circuit.Sat w) :
    word w (column "COL_NEXT_TOKEN_ID_AFTER") = word w (column "COL_NEXT_TOKEN_ID_BEFORE") + 1 := by
  have h : (⟨⟨-1, [(column "COL_NEXT_TOKEN_ID_AFTER",1),(column "COL_NEXT_TOKEN_ID_BEFORE",-1),(column "COL_TOKEN_LOAD",-1)]⟩,
      k 1, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 1 rows1
  apply incWord (nextTokenBound sat)
  apply sub_eq_zero.mp
  simpa [Row.holds_bilinear, k, Lin.eval, (loadsOff sel sat (by decide)).2, sub_eq_add_neg, add_comm, add_left_comm, add_assoc] using h

theorem solveTarget (t n tag : ZMod Params.v1Modulus) (h : -tag + (t + -(4 * n)) = 0) : t = 4 * n + tag :=
  calc t = (-tag + (t + -(4 * n))) + (4 * n + tag) := by ring
    _ = 4 * n + tag := by rw [h, zero_add]

/-- The callee is the UTXO with the next identifier: tag one, in the packing of `coroutineCode`. -/
theorem newUtxoTarget {w} (sel : Selected .newUtxo w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_TARGET") = 4 * word w (column "COL_NEXT_UTXO_ID_BEFORE") + 1 := by
  have h : (⟨k 1, ⟨-1, [(column "COL_CALL_TARGET",1),(column "COL_NEXT_UTXO_ID_BEFORE",-4)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 2 rows2
  simp [Row.holds_bilinear, k, Lin.eval] at h
  have eqn : circuit.env w (column "COL_CALL_TARGET") = 4 * circuit.env w (column "COL_NEXT_UTXO_ID_BEFORE") + 1 :=
    solveTarget _ _ 1 h
  have bound := nextUtxoBound sat
  unfold word
  rw [eqn]
  simp only [Fin.val_add, Fin.val_mul]
  change ((((4 * _) % Params.v1Modulus + 1) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

/-- The callee is the token with the next identifier: tag two, in the packing of `coroutineCode`. -/
theorem mintTarget {w} (sel : Selected .mint w) (sat : circuit.Sat w) :
    word w (column "COL_CALL_TARGET") = 4 * word w (column "COL_NEXT_TOKEN_ID_BEFORE") + 2 := by
  have h : (⟨k 1, ⟨-2, [(column "COL_CALL_TARGET",1),(column "COL_NEXT_TOKEN_ID_BEFORE",-4)]⟩, k 0, 0⟩ :
      Row Params.v1Modulus).Holds (circuit.env w) := exported sel sat 2 rows2
  simp [Row.holds_bilinear, k, Lin.eval] at h
  have eqn : circuit.env w (column "COL_CALL_TARGET") = 4 * circuit.env w (column "COL_NEXT_TOKEN_ID_BEFORE") + 2 :=
    solveTarget _ _ 2 h
  have bound := nextTokenBound sat
  unfold word
  rw [eqn]
  simp only [Fin.val_add, Fin.val_mul]
  change ((((4 * _) % Params.v1Modulus + 2) % Params.v1Modulus : Nat) : Int) = _
  unfold Params.v1Modulus
  omega

/-- A script initiates a constructor, attachment or method call. -/
def scriptCall (op : Opcode) := op = .newUtxo ∨ op = .mint ∨ op = .attach ∨ op = .callMethod ∨ op = .callCoordinator
instance (op : Opcode) : Decidable (scriptCall op) := by unfold scriptCall; infer_instance

/-- A script caller has both coroutine kind bits clear. -/
theorem scriptCaller {op w} (which : scriptCall op) (sel : Selected op w) (sat : circuit.Sat w) :
    ∃ i : Int, word w (column "COL_CURR_BEFORE") = 4 * i := by
  have gate : (⟨k 1, lc [(currBit 0,1),(currBit 1,2)], k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) := by
    rcases which with rfl | rfl | rfl | rfl | rfl
    · exact exported sel sat 2 rows2
    · exact exported sel sat 2 rows2
    · exact exported sel sat 3 rows3
    · exact exported sel sat 3 rows3
    · exact exported sel sat 3 rows3
  obtain ⟨lo, hi, q, eq⟩ := currKind sat
  simp [Row.holds_bilinear, lc, k, Lin.eval] at gate
  refine ⟨q, ?_⟩
  change ((circuit.env w currBefore).val : Int) = 4 * q
  rcases lo with l | l <;> rcases hi with h | h <;> rw [l, h] at gate eq <;>
    first | exact absurd gate (by decide) | (simp only [Fin.val_zero] at eq; omega)

/-- The coordinator can call from a script or handler body. The callee starts with the same
scope head and zero local depth, waiting for constructor or program entry. -/
theorem scriptCallPhase {op w} (which : scriptCall op) (sel : Selected op w) (sat : circuit.Sat w) :
    (word w phaseBefore = 0 ∨ word w phaseBefore = 4) ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = (if op = .attach ∨ op = .callMethod ∨ op = .callCoordinator then 7 else 6) ∧
    circuit.env w (column "COL_EFFECT_DEPTH_AFTER") = 0 ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") := by
  rcases which with rfl | rfl | rfl | rfl | rfl <;> (
    refine ⟨?_, fixedValue _ _ (by first | exact exported sel sat 2 rows2 | exact exported sel sat 3 rows3), zeroValue _ (exported sel sat 5 rows5),
      wordEq _ _ (exported sel sat 5 rows5)⟩
    have gate : (⟨k 1, lc [(phaseBit 0,1),(phaseBit 1,1),(phaseBit 3,1)], k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
      by first | exact exported sel sat 2 rows2 | exact exported sel sat 3 rows3
    have packed : (⟨lc [(phaseBit 0,1),(phaseBit 1,2),(phaseBit 2,4),(phaseBit 3,8)], k 1, varLC phaseBefore, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
      exported sel sat 85 rows85
    simp [Row.holds_bilinear, lc, k, varLC, Lin.eval] at gate packed
    unfold word
    rw [← packed]
    have bit (i : Nat) (h : bitRow (phaseBit i) ∈ rows85.map TaggedRow.row) :=
      bit_of_row w sat _ (fromChunk _ rfl 85 rfl h)
    rcases bit 0 (by decide) with h₀ | h₀ <;>
      rcases bit 1 (by decide) with h₁ | h₁ <;>
      rcases bit 2 (by decide) with h₂ | h₂ <;>
      rcases bit 3 (by decide) with h₃ | h₃ <;>
      rw [h₀,h₁,h₂,h₃] <;> rw [h₀,h₁,h₃] at gate <;> revert gate <;> decide)

/-- The frame a constructor call pushes is a constructor frame and not an effect frame. -/
theorem constructorFrame {minting w} (sel : Selected (constructorCall minting) w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CALL_FRAME_IS_EFFECT") = 0 ∧ circuit.env w constructorFlag = 1 := by
  cases minting <;> (exact ⟨zeroValue _ (exported sel sat 1 rows1), unitValue _ (exported sel sat 1 rows1)⟩)

/-- Entry, Attach, CallMethod and CallCoordinator push regular program frames. -/
theorem programFrame {op w} (which : op = .attach ∨ op = .callMethod ∨ op = .callCoordinator ∨ op = .beginExecution) (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CALL_FRAME_IS_EFFECT") = 0 ∧ circuit.env w constructorFlag = 0 := by
  rcases which with rfl | rfl | rfl | rfl <;> exact ⟨zeroValue _ (exported sel sat 1 rows1), zeroValue _ (exported sel sat 1 rows1)⟩

/-- A named call hands its arguments and identity to the callee in the
pending registers. -/
theorem callHandoff {op w} (which : op = .newUtxo ∨ op = .mint ∨ op = .callMethod ∨ op = .callCoordinator ∨ op = .beginExecution) (sel : Selected op w) (sat : circuit.Sat w) :
    (∀ i : Fin 4, word w (column "COL_PENDING_VALUE_AFTER" i) = word w (column "COL_ARGUMENT_ROOT" i)) ∧
    (∀ i : Fin 8, word w (column "COL_PENDING_METHOD_AFTER" i) = word w (column "COL_METHOD_HASH_VALUE" i)) := by
  rcases which with rfl | rfl | rfl | rfl | rfl <;> (
    constructor <;> intro i <;> apply wordEq <;> fin_cases i <;>
      first | exact exported sel sat 3 rows3 | exact exported sel sat 4 rows4)

/-- Constructor entry checks the UTXO tag on the running coroutine. -/
theorem enterConstructorUtxo {w} (sel : Selected .enterConstructor w) (sat : circuit.Sat w) :
    ∃ i : Int, word w (column "COL_CURR_BEFORE") = 4 * i + 1 := by
  have gate : (⟨k 1, ⟨-1, [(currBit 0,1),(currBit 1,2)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    exported sel sat 2 rows2
  obtain ⟨lo, hi, q, eq⟩ := currKind sat
  simp [Row.holds_bilinear, Lin.eval, k] at gate
  refine ⟨q, ?_⟩
  change ((circuit.env w currBefore).val : Int) = 4 * q + 1
  rcases lo with l | l <;> rcases hi with h | h <;> rw [l, h] at gate eq <;>
    first | exact absurd gate (by decide) | (simp only [Fin.val_zero, show (1 : F).val = 1 by rfl] at eq; omega)

/-- Both token entry points check the token tag on the running coroutine. -/
theorem tokenEntry {op w} (entry : op = .enterMint ∨ op = .enterAttach) (sel : Selected op w) (sat : circuit.Sat w) :
    ∃ i : Int, word w (column "COL_CURR_BEFORE") = 4 * i + 2 := by
  have gate : (⟨k 1, ⟨-2, [(currBit 0,1),(currBit 1,2)]⟩, k 0, 0⟩ : Row Params.v1Modulus).Holds (circuit.env w) :=
    by rcases entry with rfl | rfl
       · exact exported sel sat 2 rows2
       · exact exported sel sat 3 rows3
  obtain ⟨lo, hi, q, eq⟩ := currKind sat
  simp [Row.holds_bilinear, Lin.eval, k] at gate
  refine ⟨q, ?_⟩
  change ((circuit.env w currBefore).val : Int) = 4 * q + 2
  rcases lo with l | l <;> rcases hi with h | h <;> rw [l, h] at gate eq <;>
    first | exact absurd gate (by decide) | (simp only [Fin.val_zero, show (1 : F).val = 1 by rfl] at eq; omega)

/-- Entering a constructor changes the phase and keeps the effect context. -/
theorem enterConstructorPhase {minting w} (sel : Selected (constructorEntry minting) w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 6 ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = 1 ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  cases minting <;> (
    exact ⟨fixedValue _ _ (exported sel sat 2 rows2), fixedValue _ _ (exported sel sat 2 rows2),
      wordEq _ _ (exported sel sat 5 rows5), wordEq _ _ (exported sel sat 5 rows5)⟩)

theorem enterConstructorFrame {minting w} (sel : Selected (constructorEntry minting) w) (sat : circuit.Sat w) :
    circuit.env w constructorFlag = 1 := by
  cases minting <;> (exact unitValue _ (exported sel sat 1 rows1))

/-- Entry consumes the argument and identity registers supplied by the caller. -/
theorem entryHandoff {op w} (entry : op = .enterConstructor ∨ op = .enterMint ∨ op = .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) :
    (∀ i : Fin 4, word w (column "COL_PENDING_VALUE_BEFORE" i) = word w (column "COL_ARGUMENT_ROOT" i)) ∧
    (∀ i : Fin 8, word w (column "COL_PENDING_METHOD_BEFORE" i) = word w (column "COL_METHOD_HASH_VALUE" i)) := by
  rcases entry with rfl | rfl | rfl <;> (
    constructor <;> intro i <;> symm <;> apply wordEq <;> fin_cases i <;> exact exported sel sat 5 rows5)

theorem mintOwner {w} (sel : Selected .enterMint w) (sat : circuit.Sat w) :
    word w (column "COL_EVENT_OWNER") = word w (column "COL_CURR_BEFORE") :=
  wordEq _ _ (exported sel sat 1 rows1)

/-- Entering a method or attachment callback starts execution with the same effect context. -/
theorem programEntryPhase {op w} (entry : op = .enterAttach ∨ op = .enterCall)
    (sel : Selected op w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 7 ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = 0 ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") := by
  rcases entry with rfl | rfl <;>
    exact ⟨fixedValue _ _ (exported sel sat 3 rows3), fixedValue _ _ (exported sel sat 3 rows3),
      wordEq _ _ (exported sel sat 5 rows5), wordEq _ _ (exported sel sat 5 rows5)⟩

theorem enterCallFrame {w} (sel : Selected .enterCall w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CALL_FRAME_IS_EFFECT") = 0 ∧ circuit.env w constructorFlag = 0 :=
  ⟨zeroValue _ (exported sel sat 1 rows1), zeroValue _ (exported sel sat 1 rows1)⟩

/-- Yield starts registration only in the executing phase, with no local scopes open. -/
theorem yieldPhase {w} (sel : Selected .yieldBegin w) (sat : circuit.Sat w) :
    circuit.env w (column "COL_CURR_PHASE_BEFORE") = 0 ∧
    circuit.env w (column "COL_CURR_PHASE_AFTER") = 3 ∧
    circuit.env w (column "COL_EFFECT_DEPTH_BEFORE") = 0 ∧
    word w (column "COL_EFFECT_HEAD_AFTER") = word w (column "COL_EFFECT_HEAD_BEFORE") ∧
    word w (column "COL_EFFECT_DEPTH_AFTER") = word w (column "COL_EFFECT_DEPTH_BEFORE") :=
  ⟨fixedValue _ _ (exported sel sat 2 rows2), fixedValue _ _ (exported sel sat 2 rows2),
    zeroValue _ (exported sel sat 5 rows5), wordEq _ _ (exported sel sat 5 rows5),
    wordEq _ _ (exported sel sat 5 rows5)⟩

end ExecutionRows
