import Starstream
import Lean.Data.Json

/-! Decode the Serde representation in src/trace.rs. Only the adapter depends on JSON. -/
open Lean Starstream

namespace Replay

abbrev Decode := Except String

private def field (j : Json) (key : String) : Decode Int := do
  return ← (← j.getObjVal? key).getNat?

private def items (j : Json) (key : String) (decode : Json → Decode α) : Decode (List α) := do
  (← (← j.getObjVal? key).getArr?).toList.mapM decode

-- Rust stores canonical unsigned field words. Leave invalid words out of range
-- so valid_value rejects them at the corresponding step.
private def value (j : Json) (key : String) : Decode StarstreamValue :=
  items j key fun word => do
    let n : Int ← word.getNat?
    let modulus := 2 * FIELD_HALF + 1
    return if FIELD_HALF < n && n < modulus then n - modulus else n

-- EventIdentity::to_hex prints the high limb first within each pair.
private def identity (j : Json) : Decode EventIdentity := do
  let words : List Nat ← fromJson? j
  let [a, b, c, d, e, f, g, h] := words | throw "expected eight identity limbs"
  unless words.all (· < 2^32) do throw "identity limb exceeds u32"
  return String.ofList <| [b, a, d, c, f, e, h, g].flatMap fun word =>
    let digits := Nat.toDigits 16 word
    List.replicate (8 - digits.length) '0' ++ digits

-- Replay only checks identity equality. Pin the actual spelling to tests/method_hash.rs.
#guard (identity (toJson ([0x01234567, 0x89abcdef, 0xfedcba98, 0x76543210,
    0x0badcafe, 0xdeadbeef, 0xffffffff, 0x80000000] : List Nat))).toOption ==
  some "89abcdef0123456776543210fedcba98deadbeef0badcafe80000000ffffffff"

private def resources (j : Json) : Decode ResourceArguments := do
  let args ← j.getObjVal? "resources"
  let kinds ← field args "kinds"
  let handles ← items args "handles" Json.getInt?
  return handles.zipIdx.map fun (handle, i) => ⟨kinds / 4^i % 4, handle⟩

private def event (j : Json) : Decode Event := do
  let id := fun key => j.getObjVal? key >>= identity
  match ← (← j.getObjVal? "event").getStr? with
  | "set_storage" =>
    let storage ← value j "storage"
    match ← j.getObjVal? "kind" with
    | .str "utxo" => return .SetStorage storage
    | kind => return .SetTokenStorage storage (← field (← kind.getObjVal? "token") "token_type_id")
  | "preload_method" => return .PreloadMethod (← id "method")
  | "get_storage" => return .GetStorage (← value j "storage")
  | "get_token_storage" => return .GetTokenStorage (← field j "token_type_id") (← value j "storage")
  | "read_abi" => return .ReadAbi (← id "method")
  | "skip_consumed" => return .SkipConsumed
  | "finalize_coordinator" => return .FinalizeCoordinator
  | "finish_transaction" => return .FinishTransaction
  | "begin_execution" =>
    return .BeginExecution (← id "script") (← value j "arguments") (← items j "resource_ids" Json.getInt?)
  | "call_coordinator" =>
    return .CallCoordinator (← id "script") (← value j "arguments") (← resources j)
  | "new_utxo" => return .NewUtxo (← id "constructor") (← value j "arguments")
  | "mint" => return .Mint (← id "constructor") (← value j "arguments")
  | "enter_mint" =>
    return .EnterMint (← id "constructor") (← value j "arguments") (← field j "token_type_id")
  | "enter_constructor" => return .EnterConstructor (← id "constructor") (← value j "arguments")
  | "yield_begin" => return .YieldBegin
  | "register_method" => return .RegisterMethod (← id "method")
  | "return" => return .Return (← value j "result")
  | "receive_new_resource_handle" => return .ReceiveNewResourceHandle (← field j "resource")
  | "call_method" => return .CallMethod (← field j "resource") (← id "method") (← value j "arguments")
  | "has_method" =>
    return .HasMethod (← field j "resource") (← id "method") (← (← j.getObjVal? "present").getBool?)
  | "upcast" => return .Upcast (← field j "source") (← field j "result")
  | "attach" => return .Attach (← field j "token") (← field j "destination")
  | "enter_attach" => return .EnterAttach (← field j "destination") (← field j "token_type_id")
  | "receive_call_result" => return .ReceiveCallResult (← value j "result")
  | "enter_call" => return .EnterCall (← id "method") (← value j "arguments") (← resources j)
  | "push_effect_handler_frame" => return .PushEffectHandlerFrame (← field j "frame_id")
  | "add_effect_handler" => return .AddEffectHandler (← id "effect")
  | "assert_signed_by" => return .AssertSignedBy (← field j "key")
  | "pop_effect_handler_frame" => return .PopEffectHandlerFrame
  | "raise_effect" => return .RaiseEffect (← id "effect") (← value j "arguments")
  | "skip_effect_handler" => return .SkipEffectHandler
  | "enter_effect_handler" =>
    return .EnterEffectHandler (← field j "frame_id") (← id "effect") (← value j "arguments")
  | "exit_effect_handler" => return .ExitEffectHandler (← value j "result")
  | "resume_effect" => return .ResumeEffect (← value j "result")
  | tag => throw s!"unknown event {tag}"

private def statement (j : Json) : Decode TransactionStatement := do
  let entry ← j.getObjVal? "entry"
  return {
    inputs := ← items j "inputs" fun u => do
      return ⟨← value u "storage", ← items u "methods" identity⟩
    input_tokens := ← items j "input_tokens" fun t => do
      return ⟨← field t "owner", ← value t "storage"⟩
    entry := ⟨← identity (← entry.getObjVal? "script"), ← value entry "arguments",
              ← items entry "resource_ids" Json.getInt?⟩
    outputs := ← items j "outputs" fun u => do
      return ⟨← field u "utxo", ← value u "storage", ← items u "methods" identity⟩
    output_tokens := ← items j "output_tokens" fun t => do
      return ⟨← field t "token", ← field t "owner", ← value t "storage"⟩
    signers := Std.ExtHashSet.ofList (← items j "signers" Json.getInt?) }

def run (request : Json) : Decode Json := do
  let events ← items request "trace" event
  let expected ← match ← request.getObjVal? "statement" with
    | .null => pure none
    | j => some <$> statement j
  let mut state := match expected with
    | none => new_tx
    | some tx => new_transaction (tx.input_tokens.map (·.owner)) tx.signers
  for e in events, i in [:events.length] do
    let some next := step state e | return Json.mkObj [("rejected_step", toJson i)]
    state := next
  let complete := match expected with
    | none => execution_finished state
    | some tx => verify_transaction state tx
  return if complete then .str "accepted" else .str "incomplete"

end Replay

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  match Json.parse input >>= Replay.run with
  | .ok verdict => IO.println verdict.compress
  | .error msg => throw (IO.userError msg)
