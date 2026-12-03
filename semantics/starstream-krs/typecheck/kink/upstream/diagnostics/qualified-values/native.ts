import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("qualified-values.star", {
  E0001: "unbound-name",
  E0017: "unknown-namespace",
});
