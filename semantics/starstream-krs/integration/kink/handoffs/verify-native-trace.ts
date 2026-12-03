import { join } from "node:path";
import { checkCapturedReplay } from "./interleave";
import { captureNativeTransaction } from "./observe-native-transaction";

const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ??
  join(import.meta.dir, "../../../target/debug/starstream-native-oracle");
const { cells: { trace } } = captureNativeTransaction(await Bun.stdin.arrayBuffer());
if (trace.outcome !== "captured") {
  console.log(JSON.stringify({ end: "could-not-apply", reason: trace.reason, readings: [] }));
} else {
  const { result } = checkCapturedReplay(oracle, {
    ...trace,
    coordinators: trace.coordinator_processes,
    utxos: trace.utxo_processes,
    tokens: trace.token_processes,
  });
  if (result.replay.outcome === "unavailable") {
    console.log(JSON.stringify({ end: "could-not-apply", reason: result.replay.reason, readings: [] }));
  } else if (result.replay.outcome !== "verified" || !result.replay.removed_finalization_rejected) {
    throw new Error("Expected replay to accept the original transaction and reject missing finalization");
  } else {
    console.log(JSON.stringify({
      end: "final", cells: { replay: { Verified: { removed_finalization_rejected: true } } }, readings: [],
    }));
  }
}
