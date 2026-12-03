import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("named-variant-let-else.star", {
  E0001: "unbound-name",
  E0002: "duplicate-local",
  E0010: "missing-return",
  E0024: "enum-payload-mismatch",
  E0025: "enum-scrutinee-mismatch",
  E0058: "let-else-fallthrough",
});
