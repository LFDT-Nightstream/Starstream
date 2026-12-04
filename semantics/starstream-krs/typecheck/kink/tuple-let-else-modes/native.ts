import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("tuple-let-else-modes.star", {
  E0004: "immutable-assignment",
  E0008: "type-mismatch",
  E0011: "unknown-parameter-type",
  E0045: "public-binding-requires-disclosure",
});
