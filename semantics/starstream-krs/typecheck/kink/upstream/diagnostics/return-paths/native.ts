import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("return-path.star", {
  E0009: "return-mismatch",
  E0010: "missing-return",
  E0062: "value-in-if-without-else",
});
