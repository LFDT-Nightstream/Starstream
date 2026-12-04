import { compareNativeDiagnostic } from "../../../native-diagnostic";

if (!Bun.env.STARSTREAM_MODULE_CHECK_ORACLE) {
  throw new Error("Set STARSTREAM_MODULE_CHECK_ORACLE to the native module checker built at 583a8b25");
}
await compareNativeDiagnostic("nested-qualified-values.star", {
  E0001: "unbound-name",
  E0017: "unknown-namespace",
});
