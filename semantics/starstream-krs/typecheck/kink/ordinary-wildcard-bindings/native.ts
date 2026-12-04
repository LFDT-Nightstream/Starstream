import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("ordinary-wildcard-bindings.star", {
  E0001: "unbound-name",
  E0002: "duplicate-local",
  E0003: "assignment-mismatch",
  E0011: "unknown-parameter-type",
  E0045: "public-binding-requires-disclosure",
});
