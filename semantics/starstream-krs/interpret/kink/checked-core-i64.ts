import assert from "node:assert/strict";
import { loadModuleGraph } from "../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../typecheck/run";
import { invokeExport } from "../run";

const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
type Inputs = Pick<WorkspaceFixture, "source" | "entry_path"> & { fixture_arguments: number[] };
type Result = { outcome: string; reason: string; guest_outcome: { Returned: { ty: string; value: number; resources: object } } };
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
const argumentsForGuest = inputs.fixture_arguments;
const argumentVector = Bun.argv[3] === "--arguments";
assert.ok(Bun.argv[3] === undefined || argumentVector);
assert.ok(argumentsForGuest.every(Number.isSafeInteger));
assert.ok(argumentsForGuest.length > 0);
if (!argumentVector) assert.equal(argumentsForGuest.length, 1);
const source = Buffer.from(inputs.source.$hex, "hex");
const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");

function checkedGuest(root: string, path: string): Result {
  const graph = elaborateGraph(loadModuleGraph(path, root));
  const end = invokeExport(graph, { contract: inputs.entry_path, name: "select", arguments: argumentsForGuest });
  assert.equal(end.class, "finished", end.reason);
  return end.cells as Result;
}

async function nativeGuest(): Promise<Result> {
  const oracle = Bun.env.STARSTREAM_CORE_I64_ORACLE ?? Bun.env.STARSTREAM_TUPLE_CORE_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_CORE_I64_ORACLE to the pinned Core Wasmtime observer");
  const provenance = await Bun.file(oracle + ".provenance.json").json() as { nativePin: string; observerSha256: string };
  assert.equal(provenance.nativePin, pin);
  assert.equal(provenance.observerSha256, Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"));
  const run = Bun.spawnSync([oracle], { stdin: Buffer.from(JSON.stringify({
    source: source.toString("utf8"), checked: true, export: "select", resultType: "i64", carrier: "i64",
    arguments: argumentsForGuest.map(String),
  })) });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const answer = JSON.parse(run.stdout.toString()) as { end: string; cells: Result };
  assert.equal(answer.end, "final");
  return answer.cells;
}

const result = mode === "--native" ? await nativeGuest() :
  await withWorkspaceFixture({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] }, checkedGuest);
assert.equal(result.outcome, "completed", result.reason);
const returned = result.guest_outcome.Returned;
assert.equal(returned.ty, "I64");
assert.deepEqual(returned.resources, {});
assert.ok(Number.isSafeInteger(returned.value));
console.log(JSON.stringify({
  end: "final",
  cells: { diagnostic: JSON.stringify({
    source_sha256: Bun.CryptoHasher.hash("sha256", source, "hex"),
    ...(argumentVector ? { arguments: argumentsForGuest } : { argument: argumentsForGuest[0] }),
    result: returned.value,
  }) },
  readings: [],
}));
