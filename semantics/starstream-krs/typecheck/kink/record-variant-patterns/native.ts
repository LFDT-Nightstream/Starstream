import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("record-variant-patterns.star", {
  E0002: "duplicate-local",
  E0018: "unknown-record-field",
  E0019: "duplicate-record-field",
  E0020: "missing-record-field",
});
