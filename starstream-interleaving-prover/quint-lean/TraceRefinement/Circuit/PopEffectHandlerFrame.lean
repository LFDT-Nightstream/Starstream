import TraceRefinement.Circuit.CircuitRow
import RangeRows

open StarstreamCircuit CircuitRow

namespace PopEffectHandlerFrame

def popEffectHandlerFrameSelector := column "COL_SEL_POP_EFFECT_HANDLER_FRAME"
def effectDepthBefore := column "COL_EFFECT_DEPTH_BEFORE"
def effectDepthAfter := column "COL_EFFECT_DEPTH_AFTER"

open RangeRows PGLApplication ProtogaLattice ProtogaLattice.Exec.Circuit in
theorem depthDecrement (w : circuit.Assignment) (satisfied : circuit.Sat w)
    (active : circuit.env w popEffectHandlerFrameSelector = 1) (positive : 0 < word w effectDepthBefore) :
    word w effectDepthAfter = word w effectDepthBefore - 1 := by
  let row : Row Params.v1Modulus := ⟨varLC popEffectHandlerFrameSelector, lc [(effectDepthAfter, 1), (effectDepthBefore, -1), (one, 1)], lc [], 0⟩
  have mem : row ∈ rows5.map TaggedRow.row := by decide
  have eq := satisfied.2 _ (fromChunk _ rfl 5 rfl mem)
  have hone : circuit.env w one = 1 := satisfied.1
  simp [row, Row.holds_bilinear, varLC, lc, Lin.eval, active, hone] at eq
  have eq' : circuit.env w effectDepthAfter + 1 = circuit.env w effectDepthBefore := by
    apply sub_eq_zero.mp
    simpa only [sub_eq_add_neg, add_assoc, add_left_comm, add_comm] using eq
  have vals := congrArg Fin.val eq'
  simp only [Fin.val_add] at vals
  change ((circuit.env w effectDepthAfter).val + 1) % Params.v1Modulus = _ at vals
  have bound := (circuit.env w effectDepthAfter).isLt
  unfold word at *
  unfold Params.v1Modulus at *
  omega

end PopEffectHandlerFrame
