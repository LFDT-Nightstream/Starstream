import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("effect-signatures.star", {
  E0001: "unbound-name",
  E0008: "assignment-mismatch",
  E0030: "call-argument-count",
  E0031: "call-argument-type",
});
