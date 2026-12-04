import { compareNativeDiagnostic } from "../../native-diagnostic";

await compareNativeDiagnostic("bare-qualified.star", {
  E0001: "unbound-name",
  E0003: "assignment-mismatch",
  E0025: "enum-scrutinee-mismatch",
  E0045: "public-binding-requires-disclosure",
  E0057: "refutable-let-pattern",
});
