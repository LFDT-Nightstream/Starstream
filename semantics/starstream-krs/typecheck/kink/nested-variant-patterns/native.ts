import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("nested-variants.star", {
  E0024: "enum-payload-mismatch",
  E0025: "enum-scrutinee-mismatch",
  E0027: "non-exhaustive-match",
  E0028: "unreachable-pattern",
});
