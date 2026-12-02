import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { guestTrace } from "../../../integration/kink/handoffs/guest-transaction";
import type { WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { loadWorkspaceGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { interpretProgram } from "../../run";

type Inputs = WorkspaceFixture & { fixture_arguments?: number[] };

async function workspace(inputs: Inputs, root: string) {
  assert.ok(inputs.workspace);
  const paths = [inputs.entry_path, ...inputs.fixture_paths];
  const sources = [inputs.source, ...inputs.fixture_sources];
  assert.equal(paths.length, sources.length);
  assert.equal(new Set(paths).size, paths.length);
  for (const [index, path] of paths.entries()) {
    assert.ok(path.split("/").every(part => part && part !== "." && part !== ".." && !part.includes("\\")));
    const file = join(root, path);
    await mkdir(dirname(file), { recursive: true });
    await Bun.write(file, Buffer.from(sources[index].$hex, "hex"));
  }
}

function guest(root: string, module: string, calls: string[]) {
  const artifact = elaborateGraph(loadWorkspaceGraph(root));
  const constructor = { Declared: { module, kind: "Constructor", name: "Holder::new" } };
  const method = (name: string) => ({ Declared: { module, kind: "Method", name: "Holder::" + name } });
  const actions = [{ ConstructResource: { target: constructor, arguments: [] } }, ...calls.map(name => ({
    CallResourceMethod: { handle: 0, target: method(name), arguments: [] },
  }))];
  const result = interpretProgram(artifact, actions, module);
  assert.equal(result.class, "finished");
  assert.equal(result.cells.outcome, "completed", result.reason);
  const exposures = guestTrace(result).instance_events.flatMap(event => {
    if (!("Suspend" in event)) return [];
    assert.equal(event.Suspend.handle, 0);
    const names = [];
    for (let methods = event.Suspend.methods; methods !== "End"; methods = methods.Method.rest) {
      names.push(methods.Method.name);
    }
    return [names];
  });
  assert.equal(exposures.length, 1 + calls.length);
  return exposures;
}

function native(root: string, calls: string[]): string[][] {
  const oracle = Bun.env.STARSTREAM_ABI_EXPOSURE_RUNTIME_ORACLE ?? join(import.meta.dir, ".native-oracle");
  const result = Bun.spawnSync([oracle, root, ...calls]);
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const phases: unknown = JSON.parse(result.stdout.toString());
  assert.ok(Array.isArray(phases) && phases.length === calls.length + 1);
  assert.ok(phases.every(phase => Array.isArray(phase) && phase.every(name => typeof name === "string")));
  return phases;
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
const root = await mkdtemp(join(tmpdir(), "starstream-guest-abi-exposure-"));
try {
  await workspace(inputs, root);
  const [advances = 0, ...extra] = inputs.fixture_arguments ?? [];
  assert.ok(Number.isSafeInteger(advances) && advances >= 0 && !extra.length);
  const calls = Array.from({ length: advances }, () => "advance");
  const side = Bun.argv[2];
  assert.ok(side === "guest" || side === "native");
  const phases = side === "guest" ? guest(root, inputs.entry_path, calls) : native(root, calls);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(phases) }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
} finally {
  await rm(root, { recursive: true, force: true });
}
