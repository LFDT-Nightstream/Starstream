import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("enum-variants.star", {
  E0001: "unbound-name",
  E0008: "match-arm-type-mismatch",
  E0025: "enum-scrutinee-mismatch",
  E0028: "unreachable-pattern",
  E0029: "not-callable",
  E0030: "call-argument-count",
  E0031: "call-argument-type",
});
