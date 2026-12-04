import { compareNativeDiagnostic } from "../native-diagnostic";

if (!Bun.env.STARSTREAM_MODULE_CHECK_ORACLE) {
  throw new Error("Set STARSTREAM_MODULE_CHECK_ORACLE to the pinned native module checker");
}
await compareNativeDiagnostic("effect-return-suffix.star", {
  E0001: "unbound-name",
  E0030: "call-argument-count",
  E0044: "literal-out-of-range",
});
