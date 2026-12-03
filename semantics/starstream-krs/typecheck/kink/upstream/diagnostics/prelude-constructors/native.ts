import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("prelude-constructors.star", {
  E0001: "unbound-name",
  E0008: "assignment-mismatch",
  E0029: "not-callable",
  E0030: "call-argument-count",
});
