import TraceRefinement.Circuit.GuestEventRows
import TraceRefinement.Bridge.IoCommitment

/-! Decode the payload committed by the guest into the event consumed by the specification. -/

open StarstreamCircuit Starstream PGLApplication TraceRefinement

namespace GuestEventRows.GuestEvent

def identity (m : Fin 8 → F) : EventIdentity :=
  Vector.ofFn fun i => (m i).val

def resources (kinds : F) (handles : Fin 4 → F) : ResourceArguments :=
  (List.range 4).map fun i => {
    kind := (kinds.val : Int) / 4 ^ i % 4
    handle := if h : i < 4 then (handles ⟨i, h⟩).val else 0 }

def toEvent : GuestEvent → Event
  | .newUtxo m a => .NewUtxo (identity m) (decodeValue a)
  | .enterConstructor m a => .EnterConstructor (identity m) (decodeValue a)
  | .yieldBegin => .YieldBegin
  | .registerMethod m => .RegisterMethod (identity m)
  | .returnCall r => .Return (decodeValue r)
  | .callMethod res m a => .CallMethod res.val (identity m) (decodeValue a)
  | .enterCall m a kinds h => .EnterCall (identity m) (decodeValue a) (resources kinds h)
  | .setStorage a isToken ty =>
    if isToken = 0 then .SetStorage (decodeValue a) else .SetTokenStorage (decodeValue a) ty.val
  | .getStorage r => .GetStorage (decodeValue r)
  | .raiseEffect m a => .RaiseEffect (identity m) (decodeValue a)
  | .enterEffectHandler fid m a => .EnterEffectHandler fid.val (identity m) (decodeValue a)
  | .exitEffectHandler r => .ExitEffectHandler (decodeValue r)
  | .resumeEffect r => .ResumeEffect (decodeValue r)
  | .receiveNewResourceHandle res => .ReceiveNewResourceHandle res.val
  | .receiveCallResult r => .ReceiveCallResult (decodeValue r)
  | .pushEffectHandlerFrame fid => .PushEffectHandlerFrame fid.val
  | .addEffectHandler m => .AddEffectHandler (identity m)
  | .popEffectHandlerFrame => .PopEffectHandlerFrame
  | .callCoordinator m a kinds h => .CallCoordinator (identity m) (decodeValue a) (resources kinds h)
  | .assertSignedBy lo hi => .AssertSignedBy (lo.val + 2^32 * (hi.val : Int))
  | .attach token dest => .Attach token.val dest.val
  | .enterAttach ty dest => .EnterAttach dest.val ty.val
  | .upcast source result => .Upcast source.val result.val
  | .getTokenStorage r ty => .GetTokenStorage ty.val (decodeValue r)
  | .mint m a => .Mint (identity m) (decodeValue a)
  | .enterMint m a ty => .EnterMint (identity m) (decodeValue a) ty.val
  | .hasMethod res m present => .HasMethod res.val (identity m) (decide ((present.val : Int) = 1))

end GuestEventRows.GuestEvent
