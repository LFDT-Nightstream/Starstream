import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { interpretProgram } from "../../run";
import { oraclePath, provenance } from "../disclosure-execution/provenance";

const fixtures = {
  "named-payload-guest.star": {
    sha256: "8a16d6c1dde1d5a9cfc3c16ff62a7c45f7cb2f96fb0f43bb9f6afd30424da87b",
    events: [41, 58, 5, 6],
  },
  "positional-payload-guest.star": {
    sha256: "18c2d08a24d8f833d293c628693ab8a7f20c794e4250117659feedf4c219e0fd",
    events: [41, 58, 5, 6],
  },
  "foreign-after-default-guest.star": {
    sha256: "04e25c90fb67c5784333179c38b43fd37892cceee58f82cd2c331281ed76f1af",
    events: [0, 0],
  },
  "projected-tuple-option-guest.star": {
    sha256: "7a786a400a7551bda797cb6132c14614bd155465f7fdfce992064aeafe7748de",
    events: [41, 58, -1, -1],
  },
  "projected-tuple-record-guest.star": {
    sha256: "d95bb252ad41abe987600c5988a2942acc179b4519867eeebb744367b1307895",
    events: [41, 58, -1],
  },
  "record-declared-tuple-guest.star": {
    sha256: "73cd7a1463ef976e6aefaf2ed3d09a232200fbd8fb729b2a041386edee7838c3",
    events: [41, -1, -1],
  },
  "result-option-record-guest.star": {
    sha256: "4305bd7c8162db616bd60fa33fc3c18f33e75a035ef7a174c32160a12dd6f1aa",
    events: [1, 2, 37],
  },
  "match-join-layout-guest.star": {
    sha256: "b5e68911e49db9eff0d80414d8db29ef6b9c4534e12175ffa9bbca4dd5e2e682",
    events: [41, 58, 17],
  },
  "prelude-helper-local-guest.star": {
    sha256: "eb3ed5913ca444c4d46527d2694efe7f2d5e0ef251c050c4cde088ec052281e4",
    events: [1, 2, 37],
  },
  "prelude-helper-bare-import-guest.star": {
    sha256: "a46556eda29a3ada2a138d01d6144a02934d5b1788ded50c859b2d858c678196",
    events: [1, 2, 37],
    workspace: true,
  },
  "prelude-helper-namespace-import-guest.star": {
    sha256: "1fad13cb7bb16a1b39385aa46165d86ae98e157d9911a4309460f98e506cc27f",
    events: [1, 2, 37],
    workspace: true,
  },
} as const;

type Input = Pick<WorkspaceFixture, "source"> &
  Partial<Pick<WorkspaceFixture, "workspace" | "fixture_paths" | "fixture_sources">> &
  { entry_path: keyof typeof fixtures; test_name: string };
type Trace = { application_events: { Emit: {
  declaration: { AbiEvent: { module: string; abi: string; name: string } }; values: unknown[];
} }[] };

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
assert.equal(protocol, "kink-implementation/6");
assert.ok(Object.hasOwn(fixtures, inputs.entry_path));
assert.equal(inputs.test_name, "Observe");
const fixture = fixtures[inputs.entry_path];
const scope = Bun.argv[3];
assert.ok(scope === undefined || scope === "projected-tuple" || scope === "record-tuple");
const fixtureDirectory = scope === undefined
  ? join(import.meta.dir, "fixtures")
  : join(import.meta.dir, "../../../typecheck/kink/name-resolution/enum-payload-record-origin", scope, "fixtures");
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), fixture.sha256);
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(fixtureDirectory, inputs.entry_path)).bytes()));
const workspace = "workspace" in fixture;
const fixturePaths = inputs.fixture_paths ?? [];
const fixtureSources = inputs.fixture_sources ?? [];
assert.equal(inputs.workspace ?? false, workspace);
assert.deepEqual(fixturePaths, workspace ? ["provider.star"] : []);
assert.equal(fixtureSources.length, fixturePaths.length);
if (workspace) {
  const provider = Buffer.from(fixtureSources[0].$hex, "hex");
  assert.equal(Bun.CryptoHasher.hash("sha256", provider, "hex"),
    "54222ed965f4b4a41749f0caf11e666b3177bb5d99c61cdb5fae2560b4cbac12");
  assert.deepEqual(provider, Buffer.from(await Bun.file(join(fixtureDirectory, "prelude-helper-provider.star")).bytes()));
}

function checkedEvents(root: string, path: string) {
  const graph = elaborateGraph(loadModuleGraph(path, root));
  const module = inputs.entry_path;
  const result = interpretProgram(graph, [{ RunTest: { module, index: 0 } }], module);
  assert.equal(result.class, "finished", result.reason);
  assert.equal(result.cells.outcome, "completed");
  const { trace } = result.cells.guest as { trace: Trace };
  return trace.application_events.map(({ Emit }) => {
    assert.deepEqual(Emit.declaration, { AbiEvent: { module, abi: "Observations", name: "Value" } });
    assert.equal(Emit.values.length, 1);
    return Emit.values[0];
  });
}

async function nativeEvents(_root: string, path: string) {
  const variable = workspace ? "STARSTREAM_ENUM_PAYLOAD_WORKSPACE_NATIVE" : "STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE";
  const directory = Bun.env[variable];
  assert.ok(directory, `Set ${variable} to the pinned disclosure observer directory`);
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(),
    await provenance(directory, workspace ? "workspace" : "source"));
  const argumentsForTest = workspace ? [inputs.test_name] : ["test", inputs.test_name];
  const result = Bun.spawnSync([oraclePath(directory), path, ...argumentsForTest]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { events: number[] }).events;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const events = await withWorkspaceFixture({
  ...inputs, workspace, fixture_paths: fixturePaths, fixture_sources: fixtureSources,
}, mode === "--native" ? nativeEvents : checkedEvents);
assert.deepEqual(events, fixture.events);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(events) }, readings: [] }));
