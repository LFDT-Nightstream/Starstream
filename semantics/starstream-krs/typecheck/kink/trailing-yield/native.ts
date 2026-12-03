import { compareNativeDiagnostic } from "../native-diagnostic";

await compareNativeDiagnostic("trailing-yield.star", {
  E0047: "unavailable-yield-abi",
});
