import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("literal-let-else.star", {
  E0058: "let-else-fallthrough",
  E0044: "literal-out-of-range",
});
