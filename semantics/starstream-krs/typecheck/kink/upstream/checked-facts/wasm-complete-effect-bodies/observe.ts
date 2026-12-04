import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { canonicalJson, checkedWholeBodyFacts } from "../observe";

const model = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(model, "../..");
const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const inventories = new Map([
  ["effect_early_return.star", { routines: 0, tests: 1, handlers: 1 }],
  ["effect_outer_handler.star", { routines: 3, tests: 1, handlers: 1 }],
  ["effect_raise.star", { routines: 1, tests: 1, handlers: 1 }],
  ["effect_raise_params.star", { routines: 2, tests: 2, handlers: 2 }],
  ["effect_recursion.star", { routines: 0, tests: 1, handlers: 2 }],
]);

type Request = {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string; test_suite: string; test_name: string };
};
type Routine = { body: { statements: unknown[]; result: unknown } };
type Definition = (Routine & { kind?: "script" | "test"; ordinal?: number })
  | { kind: "utxo"; constructors: Routine[]; publicMethods?: Routine[]; implementations?: { methods: Routine[] }[] }
  | { kind: "abi" | "effect" };
type WholeModule = { module: string; imports: unknown[]; definitions: Definition[] };

function countHandlers(value: unknown): number {
  if (Array.isArray(value)) return value.reduce((count, item) => count + countHandlers(item), 0);
  if (value === null || typeof value !== "object") return 0;
  let count = 0;
  if ("kind" in value && value.kind === "try-with") {
    assert.ok("handlers" in value && Array.isArray(value.handlers));
    for (const handler of value.handlers) assert.deepEqual(handler.captures, []);
    count = value.handlers.length;
  }
  return count + Object.values(value).reduce((total, item) => total + countHandlers(item), 0);
}

const { protocol, inputs }: Request = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, "starstream-to-wasm/snapshots");
assert.equal(inputs.test_name, "inputs");
const expected = inventories.get(inputs.entry_path);
assert.ok(expected, "Expected an original checked effect fixture");
const source = Bun.spawnSync(["git", "-C", repository, "show",
  `${revision}:starstream-to-wasm/tests/inputs/${inputs.entry_path}`]);
assert.equal(source.exitCode, 0, source.stderr.toString());
assert.deepEqual(source.stdout, Buffer.from(inputs.source.$hex, "hex"));

const directory = await mkdtemp(join(tmpdir(), "starstream-whole-effect-bodies-"));
try {
  const entry = join(directory, inputs.entry_path);
  await Bun.write(entry, source.stdout);
  let facts: WholeModule;
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_CHECKED_WHOLE_EFFECT_ORACLE ?? join(import.meta.dir, ".native-oracle");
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
  let handlers = 0;
  const checkBody = ({ body }: Routine) => {
    assert.ok(body && Array.isArray(body.statements) && body.result !== undefined);
    handlers += countHandlers(body);
  };
  for (const definition of facts.definitions) {
    if (definition.kind === "abi" || definition.kind === "effect") continue;
    if (definition.kind === "utxo") {
      const members = [...definition.constructors, ...(definition.publicMethods ?? []),
        ...(definition.implementations ?? []).flatMap(implementation => implementation.methods)];
      members.forEach(checkBody);
      routines += members.length;
    } else {
      checkBody(definition);
      if (definition.kind === "test") assert.equal(definition.ordinal, tests++);
      else routines++;
    }
  }
  assert.deepEqual({ routines, tests, handlers }, expected, "Every checked routine, embedded test, and handler must be compared");
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
} finally {
  await rm(directory, { recursive: true, force: true });
}
