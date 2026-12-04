import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { defaultOracle, nativeSource, pin, sha256 } from "./provenance";

type SourceInputs = Pick<WorkspaceFixture, "entry_path" | "source">;
const mode = Bun.argv[2];
assert.ok(mode === "checker" || mode === "lowering");
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: SourceInputs };
assert.equal(protocol, "kink-implementation/6");
assert.ok(["read-after-subject-mutation.star", "assignment-unknown-name.star", "nested-captures.star"].includes(inputs.entry_path));
const source = join(packageDirectory, "typecheck/kink/upstream/diagnostics/handler-capture/fixtures", inputs.entry_path);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(await Bun.file(source).bytes()));

const oracle = Bun.env.STARSTREAM_COMPLETION_HANDLER_CAPTURE_ORACLE ?? defaultOracle;
const provenance = await Bun.file(oracle + ".provenance.json").json();
assert.deepEqual(provenance, {
  starstream: pin,
  observer_source_sha256: await sha256(nativeSource),
  observer_sha256: await sha256(oracle),
});

const { checker, lowering } = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, (_root, entry) => {
  const run = Bun.spawnSync([oracle, entry]);
  assert.equal(run.exitCode, 0, run.stderr.toString());
  return JSON.parse(run.stdout.toString());
});
console.log(JSON.stringify({
  end: "final",
  cells: { diagnostic: JSON.stringify(mode === "checker" ? { phase: checker.phase, diagnostics: checker.diagnostics } : { checker, lowering }) },
  readings: [],
}));
