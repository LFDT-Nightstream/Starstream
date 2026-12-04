import { compareNativeDiagnostic } from "../../native-diagnostic";

if (!Bun.env.STARSTREAM_MODULE_CHECK_ORACLE) {
  throw new Error("Set STARSTREAM_MODULE_CHECK_ORACLE to the native module checker built at 583a8b25");
}

await compareNativeDiagnostic("positional-payload-order.star", {
  E0001: "unbound-name",
  E0002: "duplicate-local",
  E0024: "enum-payload-mismatch",
  E0025: "enum-scrutinee-mismatch",
  E0057: "refutable-let-pattern",
  E0058: "let-else-fallthrough",
});
