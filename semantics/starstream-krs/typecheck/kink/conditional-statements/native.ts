import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("conditional-statements.star", {
  E0007: "condition-not-bool",
  E0008: "branch-type-mismatch",
  E0009: "return-mismatch",
  E0062: "value-in-if-without-else",
});
