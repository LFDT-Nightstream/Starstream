import { compareNativeDiagnostic } from "../../../native-diagnostic";

await compareNativeDiagnostic("open-prelude-values.star", { E0008: "assignment-mismatch" });
