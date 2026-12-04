import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("recursive-binding.star", {
  E0003: "assignment-mismatch",
  E0027: "non-exhaustive-match",
  E0057: "refutable-let-pattern",
  E0058: "let-else-fallthrough",
});
