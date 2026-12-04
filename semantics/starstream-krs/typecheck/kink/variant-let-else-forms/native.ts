import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("variant-let-else-forms.star", {
  E0001: "unbound-name",
  E0002: "duplicate-local",
  E0018: "unknown-record-field",
  E0025: "enum-scrutinee-mismatch",
  E0058: "let-else-fallthrough",
});
