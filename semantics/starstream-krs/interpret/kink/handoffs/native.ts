import { join } from "node:path";
import { captureNativeTransaction } from "../../../integration/kink/handoffs/observe-native-transaction";
import { workspace } from "./fixture";

type Inputs = {
  invocations: [{ CallExport: { arguments: [number, unknown, unknown] } }];
  hydrated: [{ Snapshot: { arguments: [number] } }, { Snapshot: { arguments: [number] } }];
};

const request = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
const { invocations, hydrated } = request.inputs;
if (!invocations || !hydrated) {
  throw new Error(`Expected guest invocation and hydration inputs, got ${Object.keys(request.inputs).join(", ")}`);
}
const fixturePaths = ["callee.star", "helper.star"];
const fixtureBytes = async (name: string) => ({ $hex: Buffer.from(await Bun.file(join(workspace, name)).arrayBuffer()).toString("hex") });
const nativeRequest = {
  protocol: request.protocol,
  inputs: {
    source: await fixtureBytes("root.star"),
    workspace: true,
    entry_path: "root.star",
    fixture_paths: fixturePaths,
    fixture_sources: await Promise.all(fixturePaths.map(fixtureBytes)),
    fixture_arguments: [invocations[0].CallExport.arguments[0], ...hydrated.map(({ Snapshot }) => Snapshot.arguments[0])],
  },
};
const input = new TextEncoder().encode(JSON.stringify(nativeRequest));
const { cells: { guest } } = captureNativeTransaction(input.buffer);
const outcome = guest.outcome === "returned" ? "completed" : guest.outcome === "trapped" ? "trap" : "refused";
const reason = guest.outcome === "rejected-input" ? guest.reason : "";
console.log(JSON.stringify({ end: "final", cells: { outcome, reason }, readings: [] }));
