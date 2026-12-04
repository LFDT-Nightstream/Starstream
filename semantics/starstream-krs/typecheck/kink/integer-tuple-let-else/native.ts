import { compareNativeDiagnostic } from "../native-diagnostic";

if (!Bun.env.STARSTREAM_MODULE_CHECK_ORACLE) {
  throw new Error("Set STARSTREAM_MODULE_CHECK_ORACLE to the native module checker built at 583a8b25");
}

await compareNativeDiagnostic("integer-tuple-let-else.star", {
  E0008: "pattern-literal-type-mismatch",
  E0044: "literal-out-of-range",
  E0057: "refutable-let-pattern",
  E0058: "let-else-fallthrough",
});
