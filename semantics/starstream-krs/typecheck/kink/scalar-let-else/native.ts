import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("scalar-let-else.star", {
  E0001: "unbound-name",
  E0002: "duplicate-local",
  E0003: "assignment-mismatch",
  E0004: "immutable-assignment",
  E0010: "missing-return",
  E0011: "unknown-parameter-type",
  E0045: "public-binding-requires-disclosure",
  E0058: "let-else-fallthrough",
});
