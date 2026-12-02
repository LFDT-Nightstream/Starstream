import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { cases, consumer, entry, providerDirectory } from "./fixture";

type Resource = { Declared: { module: string; kind: string; name: string } };
type Handle = { id: number; resource: Resource };
type Inputs = {
  entry: string;
  invocations: { CallExport: { name: string; arguments: { Handle: Handle }[] } }[];
  hydrated: { Snapshot: Handle & { point: number } }[];
};

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
const call = inputs.invocations[0]?.CallExport;
const handle = call?.arguments[0]?.Handle;
const snapshot = inputs.hydrated[0]?.Snapshot;
const declared = handle?.resource.Declared;
const provider = cases.find(({ provider }) => provider === declared?.module);
if (
  protocol !== "kink-implementation/6" || inputs.entry !== entry ||
  inputs.invocations.length !== 1 || call?.name !== "maybe_hello" || call.arguments.length !== 1 ||
  handle?.id !== 0 || declared?.kind !== "Utxo" || declared.name !== "Provider" || provider === undefined ||
  inputs.hydrated.length !== 1 || snapshot?.id !== handle.id || snapshot.point !== 1 ||
  snapshot.resource.Declared.module !== declared.module ||
  snapshot.resource.Declared.kind !== declared.kind || snapshot.resource.Declared.name !== declared.name
) {
  throw new Error("Expected an archived borrowed ABI capability probe");
}

const readSource = async (file: string) => ({ $hex: Buffer.from(await Bun.file(file).arrayBuffer()).toString("hex") });
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const run = Bun.spawnSync([oracle, "--borrowed-abi"], {
  stdin: Buffer.from(JSON.stringify({
    protocol,
    inputs: { source: await readSource(consumer), provider: await readSource(join(providerDirectory, provider.provider)) },
  })),
  stdout: "pipe",
  stderr: "pipe",
});
if (run.exitCode !== 0) throw new Error(run.stderr.toString().trim());
const answer = parseExactJson(run.stdout.toString()) as { end: string; cells: object; readings: unknown[] };
console.log(JSON.stringify({ ...answer, cells: { ...answer.cells, reason: "" } }));
