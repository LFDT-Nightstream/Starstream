import StarstreamCircuit.Encoding
import TraceRefinement.Spec.EffectActions

/-! How the circuit encodes Quint values in registers and memory cells. The constants come from
`StarstreamCircuit.Encoding`, which the Rust exporter generates. -/

open StarstreamCircuit lean_bridge

namespace TraceRefinement

def txPhaseCode : TxPhase → Int
  | .Loading => Encoding.TxPhase.Loading
  | .Running => Encoding.TxPhase.Running
  | .Finished => Encoding.TxPhase.Finished

def phaseCode : CurrPhase → Int
  | .Executing => Encoding.CurrPhase.Executing
  | .ConstructorExecuting => Encoding.CurrPhase.ConstructorExecuting
  | .Registering => Encoding.CurrPhase.Registering
  | .EffectHandlerExecuting => Encoding.CurrPhase.EffectHandlerExecuting
  | .CtorEnterPending => Encoding.CurrPhase.CtorEnterPending
  | .CallEnterPending => Encoding.CurrPhase.CallEnterPending
  | .CallResultPending => Encoding.CurrPhase.CallResultPending
  | .NewResourceHandlePending => Encoding.CurrPhase.NewResourceHandlePending
  | .EffectHandlerPending => Encoding.CurrPhase.EffectHandlerPending
  | .EffectResumePending => Encoding.CurrPhase.EffectResumePending

def coroutineCode : CoroutineId → Int
  | .Coord i => Encoding.packCoroutine i Encoding.CoroutineKind.Coord
  | .Utxo i => Encoding.packCoroutine i Encoding.CoroutineKind.Utxo
  | .Token i => Encoding.packCoroutine i Encoding.CoroutineKind.Token

/-- Distinct coroutines have distinct packed identifiers. -/
theorem coroutineCode_injective {a b : CoroutineId} (same : coroutineCode a = coroutineCode b) : a = b := by
  cases a <;> cases b <;>
    simp only [coroutineCode, Encoding.packCoroutine, Encoding.CoroutineKind.Coord, Encoding.CoroutineKind.Utxo,
      Encoding.CoroutineKind.Token] at same <;> (congr 1; omega)

/-- Only the transaction context, which runs no code, has code zero. -/
theorem runningOfCode {c : CoroutineId} {code : Int} (encoded : code = coroutineCode c) (positive : 0 < code) :
    c ≠ .Coord 0 := by
  rintro rfl
  rw [encoded] at positive
  exact absurd positive (by decide)

/-- Zero is the null head; arena index `i` is stored as `i+1`. -/
def headCode : Option Int → Int
  | none => 0
  | some i => i+1

end TraceRefinement
