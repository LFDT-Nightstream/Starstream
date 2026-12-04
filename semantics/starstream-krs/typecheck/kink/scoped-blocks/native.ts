import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("scoped-block.star", {
  E0001: "unbound-name",
  E0009: "return-mismatch",
});
