import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { loadWorkspaceGraph } from "../../../../../syntax/module-graph";
import { checkGraph } from "../../../../run";
import { canonicalJson, checkedWorkspaceBodyFacts } from "../observe";

type Observations = ReturnType<typeof checkedWorkspaceBodyFacts>;
const expectedBodies: Record<string, Record<string, string[]>> = {
  cross_contract: { "main.star": ["script:run", "test:0"], "other.star": ["script:helper"] },
  entry_imports_helper: { "helpers/math.star": ["helper:add"], "main.star": ["script:run"] },
  helper_codegen_error: { "helpers/wide.star": ["helper:one", "script:wide"], "main.star": ["script:run"] },
  helper_script_exported: { "helpers/extra.star": ["script:helper_script"], "main.star": ["script:run"] },
  importer_relative: { "helpers/math.star": ["helper:add"], "sub/nested.star": ["script:run"] },
  public_utxo: {
    "counter.star": ["constructor:Counter::new", "public-method:Counter::value"],
    "main.star": ["script:run", "test:0:Call a public method on an imported UTXO"],
  },
};

function bodyIdentities({ bodies }: Observations["modules"][number]) {
  return bodies.flatMap(body => {
    if ("ordinal" in body) {
      const test = `test:${body.ordinal}`;
      return [body.description === null ? test : `${test}:${body.description}`];
    }
    if ("constructors" in body) {
      const { name, constructors, publicMethods = [], privateMethods = [], implementations = [] } = body;
      return [
        ...constructors.map(member => `constructor:${name}::${member.name}`),
        ...publicMethods.map(member => `public-method:${name}::${member.name}`),
        ...privateMethods.map(member => `private-method:${name}::${member.name}`),
        ...implementations.flatMap(({ abi, methods }) => methods.map(member => `abi-method:${name}::${abi}::${member.name}`)),
      ];
    }
    assert.ok("name" in body && "body" in body, "Expected a checked routine, resource, or embedded test");
    return [`${"kind" in body && body.kind === "script" ? "script" : "helper"}:${body.name}`];
  });
}

type Request = { protocol: string; inputs: WorkspaceFixture & { test_name: string; test_suite: string } };

const request = await Bun.stdin.json() as Request;
assert.equal(request.protocol, "kink-implementation/6");
const inputs = request.inputs;
assert.equal(inputs.workspace, true);
assert.equal(inputs.test_suite, "starstream-to-wasm/multifile");
assert.match(inputs.test_name, /^[a-z_]+$/);
assert.equal(inputs.fixture_paths.length, inputs.fixture_sources.length);
const files = [inputs.entry_path, ...inputs.fixture_paths];
const bytes = [inputs.source, ...inputs.fixture_sources];
const repository = resolve(import.meta.dir, "../../../../../../..");
for (const [index, file] of files.entries()) {
  const pinned = Bun.spawnSync(["git", "show",
    `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a:starstream-to-wasm/tests/multifile/${inputs.test_name}/${file}`,
  ], { cwd: repository });
  assert.equal(pinned.exitCode, 0, pinned.stderr.toString());
  assert.deepEqual(pinned.stdout, Buffer.from(bytes[index].$hex, "hex"), file);
}

const result = await withWorkspaceFixture(inputs, (directory): Observations => {
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_CHECKED_WORKSPACE_BODY_ORACLE ?? join(import.meta.dir, "../.native-oracle");
    const child = Bun.spawnSync([oracle, "--workspace-bodies", directory]);
    assert.equal(child.exitCode, 0, child.stderr.toString());
    return JSON.parse(child.stdout.toString()) as Observations;
  }
  const checked = checkGraph(loadWorkspaceGraph(directory));
  assert.equal(checked.class, "finished", checked.reason);
  assert.equal(checked.cells.outcome, "completed");
  assert.deepEqual(checked.cells.module_diagnostics, []);
  return checkedWorkspaceBodyFacts(checked.cells.typed_module_graph);
});

const expected = expectedBodies[inputs.test_name];
assert.ok(expected, `No checked workspace body census for ${inputs.test_name}`);
assert.deepEqual(result.modules.map(module => module.id).toSorted(), Object.keys(expected).sort());
for (const module of result.modules) {
  assert.deepEqual(bodyIdentities(module), expected[module.id], module.id);
}

const observation = {
  entries: result.entries.toSorted(),
  modules: result.modules.toSorted((left, right) => left.id.localeCompare(right.id)),
};
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(observation) }, readings: [] }));
