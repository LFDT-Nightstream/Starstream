import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("result-annotations.star", {
  E0001: "unbound-name",
  E0042: "generic-arity",
  E0011: "unknown-parameter-type",
});
