import assert from "node:assert/strict";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../typecheck/run";
import {
  canonicalJSON, checkedWorkspaceFacts,
} from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { verifyFixture } from "../../event-interface/multifile-public-utxo/provenance";
import { defaultOracle, provenance } from "./build-native";

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.equal(inputs.entry_path, "main.star");
assert.deepEqual(inputs.fixture_paths, ["counter.star"]);
assert.equal(inputs.fixture_sources.length, inputs.fixture_paths.length);
verifyFixture(inputs.entry_path, inputs.source);
for (const [index, path] of inputs.fixture_paths.entries()) verifyFixture(path, inputs.fixture_sources[index]!);

function componentSpelling(name: string) {
  // The original fixture uses single-word resource and method names.
  assert.match(name, /^[A-Z]?[a-z]+$/);
  return name.toLowerCase();
}

function scalar(type: unknown): string {
  assert.ok(typeof type === "string" && /^(bool|[iu](8|16|32|64))$/.test(type),
    `Unsupported explicit method carrier ${JSON.stringify(type)}`);
  return type;
}

function checkedMethods(directory: string) {
  const end = checkGraph(loadWorkspaceGraph(directory));
  const workspace = checkedWorkspaceFacts(end as Parameters<typeof checkedWorkspaceFacts>[0]);
  assert.deepEqual(workspace.entries, [inputs.entry_path]);
  const dependency = workspace.modules.find(({ id }) => id === "counter.star");
  assert.ok(dependency, "Checked counter module is absent");
  const resources = dependency.facts.declarations.filter(({ kind }) => kind === "utxo");
  assert.equal(resources.length, 1);
  const owner = resources[0]?.name;
  assert.ok(owner, "Checked nominal receiver declaration is absent");
  const methods = Object.fromEntries(dependency.facts.signatures
    .filter(signature => signature.role === "utxo-public" && signature.owner === owner)
    .map(({ name, parameters, result }) => [componentSpelling(name), {
      receiver: { borrow: "utxo" },
      parameters: parameters.map(([parameter, type]) => [componentSpelling(parameter), scalar(type)]),
      results: result === "unit" ? [] : [scalar(result)],
    }]));
  const resource = componentSpelling(owner);
  return { [`import:starstream:self/${resource}`]: methods, [`export:${resource}`]: methods };
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const methods = await withWorkspaceFixture(inputs, async directory => {
  if (mode !== "--native") return checkedMethods(directory);
  const oracle = Bun.env.STARSTREAM_NATIVE_PUBLIC_UTXO_RESOURCE_ORACLE ?? defaultOracle;
  assert.deepEqual(await Bun.file(oracle + ".provenance.json").json(), await provenance(oracle));
  const child = Bun.spawnSync([oracle, directory, inputs.entry_path]);
  assert.equal(child.exitCode, 0, child.stderr.toString());
  return JSON.parse(child.stdout.toString()) as unknown;
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(methods) }, readings: [] }));
