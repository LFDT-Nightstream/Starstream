import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("abi-narrowing.star", {
  E0030: "call-argument-count",
  E0046: "is-check-requires-utxo",
  E0047: "unknown-abi",
  E0048: "abi-method-not-found",
  E0049: "linear-abi-method-use",
});
