import { compareNativeDiagnostic } from "../../native-diagnostic";

await compareNativeDiagnostic("disclosed-postfix.star", {
  E0021: "field-access-requires-record",
  E0022: "field-access-unknown-field",
});
