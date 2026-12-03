import assert from "node:assert/strict";
import { resolve } from "node:path";
import { packageDirectory, runDefinition } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";

const repository = resolve(packageDirectory, "../..");
const target = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const census = "80e891c0d21f80b9ed3238650313df4a4cfa03c6";

function extract(rev: string) {
  const child = Bun.spawnSync(["git", "show", `${rev}:starstream-ledger/tests/ledger.rs`], { cwd: repository });
  assert.equal(child.exitCode, 0, child.stderr.toString());
  const source = /async fn rpc_trap\(\) \{\s*let wasm = common::runtime::compile_contract\(\s*r#"([\s\S]*?)"#,/.exec(child.stdout.toString());
  assert.ok(source);
  return Buffer.from(source[1]);
}

const entry = "spinner.star";
const declared = (kind: string, name: string) => ({ Declared: { module: entry, kind, name } });
const call = (name: "spin" | "fail" | "get", handle: number) => ({ CallResourceMethod: {
  handle, target: declared("Method", `Spinner::${name}`), arguments: [],
} });

function observeCycle(inputs: string[]) {
  type State = { halt: string; steps: number; state: unknown };
  const reach = (count: number): State => {
    const command = Bun.spawnSync([Bun.env.KRS ?? "krs", "run", "--package", "starstream-interpret",
      "--definition", "run", ...inputs, "--depth", "100", "--stop-before", "STARSTREAM-INTERPRET.repeat-while",
      "--stop-count", String(count), "--output", "json"], { cwd: packageDirectory });
    assert.equal(command.exitCode, 0, command.stderr.toString());
    const { run } = JSON.parse(command.stdout.toString()) as { run: State };
    assert.equal(run.halt, "stopped");
    assert.ok(run.state);
    return run;
  };
  const first = reach(1);
  const second = reach(2);
  assert.ok(second.steps > first.steps);
  assert.deepEqual(second.state, first.state);
}

export async function observeGuest(source: Buffer) {
  assert.deepEqual(source, extract(target));
  assert.deepEqual(source, extract(census));
  const graph = await loadFixtureGraph({ source: { $hex: source.toString("hex") }, entry_path: entry,
    workspace: false, fixture_paths: [], fixture_sources: [],
  });
  const checked = elaborateGraph(graph);
  const inputs = (actions: unknown[], hydrated: unknown[]) => ["--input", `PGM=${JSON.stringify(checked)}`,
    "--input", `ENTRY=${JSON.stringify(entry)}`, "--input", `ACTIONS=${JSON.stringify(actions)}`,
    "--input", `HYDRATED=${JSON.stringify(hydrated)}`];
  const run = (actions: unknown[], hydrated: unknown[] = []) =>
    runDefinition("starstream-interpret", "run", ...inputs(actions, hydrated), "--depth", "2000");
  const create = run([{ CallExport: { name: "create", arguments: [] } }]);
  assert.equal(create.class, "finished", create.reason);
  const { Returned } = create.cells.guest_outcome as { Returned: { ty: string; value: unknown; resources: Record<string, unknown> } };
  assert.equal(Returned.ty, "Unit");
  assert.deepEqual(Returned.value, "Unit");
  const [output] = Object.values(Returned.resources);
  assert.equal(Object.keys(Returned.resources).length, 1);
  const view = (output as { Live: { resource: unknown; methods: unknown; point: number; storage: Record<string, unknown>; arguments: unknown[]; locals: unknown } }).Live;
  assert.deepEqual(view.resource, declared("Utxo", "Spinner"));
  const { methods, ...state } = view;
  const loaded = [{ Snapshot: { id: 17, ...state } }];
  observeCycle(inputs([call("spin", 17)], loaded));
  const fail = run([call("fail", 17)], loaded);
  const get = run([call("get", 17)], loaded);
  const restored = get.cells.guest_outcome as { Returned?: { resources: Record<string, unknown> } };
  assert.deepEqual(restored.Returned?.resources, { "17": output });
  return { constructor: { point: view.point, storage: view.storage, methods }, fail, get };
}
