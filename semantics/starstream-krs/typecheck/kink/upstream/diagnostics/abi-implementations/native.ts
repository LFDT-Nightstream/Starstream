import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("abi-implementation.star", {
  E0001: "unbound-name",
  E0009: "return-mismatch",
  E0030: "call-argument-count",
  E0031: "call-argument-type",
  E0048: "abi-method-not-found",
});
