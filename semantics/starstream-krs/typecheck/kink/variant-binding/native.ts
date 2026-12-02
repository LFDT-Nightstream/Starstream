import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("variant-binding.star", {
  E0001: "unbound-name",
  E0002: "duplicate-local",
  E0024: "enum-payload-mismatch",
  E0025: "enum-scrutinee-mismatch",
  E0057: "refutable-let-pattern",
});
