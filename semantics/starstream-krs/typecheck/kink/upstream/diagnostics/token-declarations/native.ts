import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("token-declarations.star", {
  E0031: "call-argument-type",
  E0043: "mint-explicit-result",
  E0048: "abi-method-not-found",
  E0052: "token-missing-mint",
  E0053: "token-missing-impl",
  E0054: "token-duplicate-impl",
  E0055: "reserved-abi-name",
});
