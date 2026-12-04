import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { canonicalJson, checkedWholeBodyFacts } from "../observe";

const model = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(model, "../..");
const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const inventories = new Map([
  ["tuple.star", { routines: 4, tests: 0 }],
  ["match_expression.star", { routines: 5, tests: 0 }],
]);

type Request = {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string; test_suite: string; test_name: string };
};
type Definition = { kind?: string; body?: { statements: unknown[]; result: unknown }; ordinal?: number };
type WholeModule = { module: string; imports: unknown[]; definitions: Definition[] };

const { protocol, inputs }: Request = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, "starstream-to-wasm/snapshots");
assert.equal(inputs.test_name, "inputs");
const expected = inventories.get(inputs.entry_path);
assert.ok(expected, "Expected an original checked pattern fixture");
const source = Bun.spawnSync(["git", "-C", repository, "show",
  `${revision}:starstream-to-wasm/tests/inputs/${inputs.entry_path}`]);
assert.equal(source.exitCode, 0, source.stderr.toString());
assert.deepEqual(source.stdout, Buffer.from(inputs.source.$hex, "hex"));

const directory = await mkdtemp(join(tmpdir(), "starstream-whole-pattern-bodies-"));
try {
  const entry = join(directory, inputs.entry_path);
  await Bun.write(entry, source.stdout);
  let facts: WholeModule;
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_CHECKED_WHOLE_PATTERN_ORACLE ?? join(import.meta.dir, ".native-oracle");
    const native = Bun.spawnSync([oracle, "--whole", directory, entry]);
    assert.equal(native.exitCode, 0, native.stderr.toString());
    facts = JSON.parse(native.stdout.toString());
  } else {
    const [{ loadModuleGraph }, { checkGraph }] = await Promise.all([
      import(join(model, "syntax/module-graph.ts")),
      import(join(model, "typecheck/run.ts")),
    ]);
    const checked = checkGraph(loadModuleGraph(entry, directory));
    assert.equal(checked.class, "finished");
    assert.equal(checked.cells.outcome, "completed");
    assert.deepEqual(checked.cells.module_diagnostics, []);
    facts = checkedWholeBodyFacts(checked.cells.typed_module_graph, inputs.entry_path) as WholeModule;
  }
  assert.equal(facts.module, inputs.entry_path);
  assert.deepEqual(facts.imports, []);
  let routines = 0;
  let tests = 0;
  for (const definition of facts.definitions) {
    if (definition.kind === "record" || definition.kind === "enum") continue;
    assert.ok(definition.body && Array.isArray(definition.body.statements) && definition.body.result !== undefined);
    if (definition.kind === "test") assert.equal(definition.ordinal, tests++);
    else routines++;
  }
  assert.deepEqual({ routines, tests }, expected, "Every checked routine and embedded test must be compared");
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
} finally {
  await rm(directory, { recursive: true, force: true });
}
