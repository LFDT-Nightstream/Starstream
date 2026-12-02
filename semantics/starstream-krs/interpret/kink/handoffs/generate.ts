import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { workspace, handoffs } from "./fixture";
import { invokeExport } from "../../run";
import { loadWorkspaceGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";

type Checkpoint = {
  resource: unknown;
  point: number;
  storage: unknown;
  methods: unknown;
  arguments: unknown[];
  locals: unknown;
};
type SetupResult = { Returned?: { resources: Record<string, { Live?: Checkpoint }> } };
type Case = { id: string; inputs: { fixture_arguments?: number[]; fixture_bad_export?: boolean } };

const graph = elaborateGraph(loadWorkspaceGraph(workspace));
const contract = "root.star";
const manifest = Bun.TOML.parse(await Bun.file(join(handoffs, "FLOW.toml")).text()) as { program: Case[] };
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "checked-graph.json"), JSON.stringify(graph));

const checkpoints = new Map<number, Checkpoint>();

function checkpoint(value: number): Checkpoint {
  const cached = checkpoints.get(value);
  if (cached) return cached;
  const end = invokeExport(graph, { contract, name: "setup", arguments: [value] });
  const outcome = end.cells.guest_outcome as SetupResult | undefined;
  const resources = Object.values(outcome?.Returned?.resources ?? {});
  const live = resources[0]?.Live;
  if (end.class !== "finished" || resources.length !== 1 || live === undefined) {
    throw new Error(`Guest setup did not produce a checkpoint for initial value ${value}: ${JSON.stringify(outcome)}`);
  }
  checkpoints.set(value, live);
  return live;
}

function seedSnapshot(value: number, id: number) {
  const live = checkpoint(value);
  const { resource, point, storage, arguments: args, locals } = live;
  return { Snapshot: { id, resource, point, storage, arguments: args, locals } };
}

for (const { id, inputs } of manifest.program) {
  if (!id.startsWith("transaction/") || inputs.fixture_bad_export) continue;
  const values = inputs.fixture_arguments;
  if (!values || values.length !== 3) throw new Error(`Expected seed and two initial values for ${id}`);
  const [seed, ...initial] = values;
  const hydrated = initial.map(seedSnapshot);
  const name = id.slice("transaction/".length);
  const actions = [{ CallExport: { name: "run", arguments: [seed, ...hydrated.map(({ Snapshot }) => ({
    Handle: { id: Snapshot.id, resource: Snapshot.resource },
  }))] } }];
  await Promise.all([
    Bun.write(join(generated, `${name}.actions.json`), JSON.stringify(actions)),
    Bun.write(join(generated, `${name}.hydrated.json`), JSON.stringify(hydrated)),
    Bun.write(join(generated, `${name}.toml`), `[inputs]
PGM = { "$data-file" = "checked-graph.json" }
ENTRY = ${JSON.stringify(contract)}
ACTIONS = { "$data-file" = ${JSON.stringify(`${name}.actions.json`)} }
HYDRATED = { "$data-file" = ${JSON.stringify(`${name}.hydrated.json`)} }
`),
  ]);
}
