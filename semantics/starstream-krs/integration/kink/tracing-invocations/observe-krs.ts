import { invokeExport } from "../../../interpret/run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { terminalGuestTrap, type InstanceEvent } from "../handoffs/interleave";

type Inputs = Pick<WorkspaceFixture, "source" | "entry_path"> & { script: string };
type GuestResult = { Trapped?: { kind: string } };
type Guest = { trace?: { instance_events?: InstanceEvent[] } };

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");

const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
const checked = elaborateGraph(graph);
const invocation = invokeExport(checked, { contract: inputs.entry_path, name: inputs.script, arguments: [] });
const result = invocation.cells.guest_outcome as GuestResult | undefined;
const guest = invocation.cells.guest as Guest | undefined;
const trap = terminalGuestTrap(guest?.trace?.instance_events ?? []);

if (invocation.cells.outcome !== "trap" || !trap || result?.Trapped?.kind !== trap.kind) {
  throw new Error(`Expected a guest trap and its matching trace event (${invocation.reason ?? invocation.class})`);
}

console.log(JSON.stringify({
  end: "final",
  cells: { failure: trap.kind, trace_completed: false },
  readings: [],
}));
