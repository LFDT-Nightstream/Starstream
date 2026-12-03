import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("match-values.star", {
  E0008: "match-arm-type-mismatch",
  E0009: "return-mismatch",
});
