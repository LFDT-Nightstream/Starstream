import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("tuple-pattern.star", {
  E0056: "tuple-pattern-shape",
  E0008: "pattern-literal-type-mismatch",
});
