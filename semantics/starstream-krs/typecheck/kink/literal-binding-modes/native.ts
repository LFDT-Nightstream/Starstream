import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("literal-binding-modes.star", {
  E0001: "unbound-name",
  E0003: "assignment-mismatch",
  E0008: "pattern-literal-type-mismatch",
  E0011: "unknown-parameter-type",
  E0044: "literal-out-of-range",
  E0045: "public-binding-requires-disclosure",
  E0057: "refutable-let-pattern",
  E0058: "let-else-fallthrough",
});
