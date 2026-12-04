import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("annotated-binding.star", {
  E0003: "assignment-mismatch",
  E0004: "immutable-assignment",
  E0008: "type-mismatch",
  E0018: "unknown-record-field",
  E0019: "duplicate-record-field",
  E0020: "missing-record-field",
  E0045: "public-binding-requires-disclosure",
  E0057: "refutable-let-pattern",
});
