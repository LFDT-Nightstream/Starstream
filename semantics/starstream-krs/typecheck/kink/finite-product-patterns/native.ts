import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("finite-patterns.star", {
  E0008: "pattern-literal-type-mismatch",
  E0027: "non-exhaustive-match",
  E0028: "unreachable-pattern",
  E0056: "tuple-pattern-shape",
});
