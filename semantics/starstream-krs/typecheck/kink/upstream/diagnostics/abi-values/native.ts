import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("abi-value.star", {
  E0003: "assignment-mismatch",
  E0046: "is-check-requires-utxo",
  E0048: "abi-method-not-found",
  E0049: "linear-abi-method-use",
});
