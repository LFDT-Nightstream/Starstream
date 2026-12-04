import assert from "node:assert/strict";
import { compareNativeDiagnostic } from "../../native-diagnostic";

const executable = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
assert.ok(executable, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker");
assert.equal(
  Bun.CryptoHasher.hash("sha256", await Bun.file(executable).bytes(), "hex"),
  "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754",
  "Expected the module checker for Starstream 583a8b2511f3ada84e9d10e2977b357e8bbc468a",
);

await compareNativeDiagnostic("erased-abi-visibility.star", {
  E0021: "field-access-requires-record",
  E0031: "call-argument-type",
  E0045: "explicit-disclosure-required",
  E0048: "abi-method-not-found",
});
