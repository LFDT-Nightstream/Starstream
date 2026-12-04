import assert from "node:assert/strict";
import { join } from "node:path";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { oraclePath as runtimePath, provenance as runtimeProvenance } from "../disclosure-execution/provenance";
import { oraclePath as checkerPath, provenance as checkerProvenance } from "./provenance";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "source" | "entry_path"> & { test_name: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.ok(["record-fallback-shadow.star", "record-fallback-shadow-distinct-type.star"].includes(inputs.entry_path));
assert.equal(inputs.test_name, "Record variant let-else exits");
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes()));

const checker = Bun.env.STARSTREAM_LET_ELSE_SHADOW_CHECKER_NATIVE;
const runtime = Bun.env.STARSTREAM_LET_ELSE_GUEST_NATIVE;
assert.ok(checker, "Set STARSTREAM_LET_ELSE_SHADOW_CHECKER_NATIVE to the pinned checker output directory");
assert.ok(runtime, "Set STARSTREAM_LET_ELSE_GUEST_NATIVE to the pinned Wasmtime observer output directory");
assert.deepEqual(await Bun.file(join(checker, "provenance.json")).json(), await checkerProvenance(checker));
assert.deepEqual(await Bun.file(join(runtime, "provenance.json")).json(), await runtimeProvenance(runtime));

const observation = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, (_root, entry) => {
  const checked = Bun.spawnSync([checkerPath(checker), entry]);
  assert.equal(checked.exitCode, 0, checked.stderr.toString());
  const typed = JSON.parse(checked.stdout.toString());
  assert.equal(typed.phase, "accepted");

  const run = Bun.spawnSync([runtimePath(runtime), entry, "test", inputs.test_name]);
  let lowering;
  if (run.exitCode === 0) {
    const { events } = JSON.parse(run.stdout.toString()) as { events: number[] };
    assert.equal(events.length, 2);
    lowering = { phase: "executed", events };
  } else {
    const stderr = run.stderr.toString();
    assert.match(stderr, /ComponentEncoder::encode failed: failed to validate component output/);
    const message = stderr.match(/type mismatch: expected [a-z0-9]+, found [a-z0-9]+/)?.[0];
    assert.ok(message, stderr);
    lowering = { phase: "component-validation", message };
  }

  return { source_sha256: new Bun.CryptoHasher("sha256").update(bytes).digest("hex"), typed, lowering };
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
