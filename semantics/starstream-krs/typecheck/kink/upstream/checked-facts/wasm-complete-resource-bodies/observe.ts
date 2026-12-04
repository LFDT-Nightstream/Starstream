import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { basename, dirname, join, resolve } from "node:path";
import { canonicalJson, checkedWholeBodyFacts } from "../observe";

const model = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(model, "../..");
const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const wasmDependency = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
const wasmDigest = "cd63cad4c4b9ac883656b7a6c24c152c82224c475cb7201ffcef696a71934889";
const expectedCounts = new Map([
  ["utxo_public.star", { routines: 5, tests: 5 }],
  ["token_attach.star", { routines: 6, tests: 1 }],
  ["inputs/require_hash_preimage.star", { routines: 4, tests: 3 }],
  ["score.star", { routines: 6, tests: 1 }],
]);

function pinned(path: string): Uint8Array {
  const source = Bun.spawnSync(["git", "-C", repository, "show", `${revision}:${path}`]);
  assert.equal(source.exitCode, 0, source.stderr.toString());
  return source.stdout;
}

type RoutineFact = { body: { statements: unknown[]; result: unknown } };
type TestFact = RoutineFact & { kind: "test"; ordinal: number; description: string | null };
type OwnerFact = { kind: "utxo"; constructors: RoutineFact[]; publicMethods?: RoutineFact[];
  implementations?: { methods: RoutineFact[] }[] }
  | { kind: "token"; members: RoutineFact[] }
  | { kind: "abi" };
type ModuleFacts = { module: string; definitions: (OwnerFact | RoutineFact | TestFact)[] };

function checkCompleteness(facts: ModuleFacts, module: string, counts: { routines: number; tests: number }) {
  assert.equal(facts.module, module);
  const routines: RoutineFact[] = [];
  const tests: TestFact[] = [];
  for (const definition of facts.definitions) {
    if ("kind" in definition) {
      if (definition.kind === "utxo") {
        routines.push(...definition.constructors, ...definition.publicMethods ?? [],
          ...definition.implementations?.flatMap(implementation => implementation.methods) ?? []);
        continue;
      }
      if (definition.kind === "token") {
        routines.push(...definition.members);
        continue;
      }
      if (definition.kind === "abi") continue;
      if (definition.kind === "test") {
        tests.push(definition);
        continue;
      }
    }
    assert.ok("body" in definition, "Every body-bearing definition needs checked body facts");
    routines.push(definition);
  }
  assert.equal(routines.length, counts.routines, "Every named routine and resource member must be compared");
  assert.equal(tests.length, counts.tests, "Every embedded test body must be compared");
  for (const [ordinal, test] of tests.entries()) {
    assert.equal(test.ordinal, ordinal, "Embedded test bodies must retain source order");
  }
  for (const { body } of [...routines, ...tests]) {
    assert.ok(Array.isArray(body.statements));
    assert.ok(body.result !== undefined);
  }
}

type Request = {
  protocol: string;
  inputs: {
    source: { $hex: string }; entry_path: string; test_suite: string; test_name: string; needs_sha256lib?: boolean;
  };
};
const { protocol, inputs }: Request = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, "starstream-to-wasm/snapshots");
assert.equal(inputs.test_name, "inputs");
const counts = expectedCounts.get(inputs.entry_path);
assert.ok(counts, "Expected an original resource Wasm snapshot fixture");
const needsWasm = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(Boolean(inputs.needs_sha256lib), needsWasm);
const sourcePath = `starstream-to-wasm/tests/inputs/${basename(inputs.entry_path)}`;
let source = pinned(sourcePath);
if (needsWasm) {
  assert.equal(Buffer.from(source).toString(), "../../../examples/require_hash_preimage.star");
  source = pinned("examples/require_hash_preimage.star");
}
assert.deepEqual(source, Buffer.from(inputs.source.$hex, "hex"));

const directory = await mkdtemp(join(tmpdir(), "starstream-whole-resource-bodies-"));
try {
  const entry = join(directory, inputs.entry_path);
  await mkdir(dirname(entry), { recursive: true });
  await Bun.write(entry, source);
  if (needsWasm) {
    const dependency = await Bun.file(Bun.env.STARSTREAM_UPSTREAM_SHA256LIB ?? join(repository, wasmDependency)).bytes();
    assert.equal(new Bun.CryptoHasher("sha256").update(dependency).digest("hex"), wasmDigest);
    const destination = join(directory, wasmDependency);
    await mkdir(dirname(destination), { recursive: true });
    await Bun.write(destination, dependency);
  }
  let facts: ModuleFacts;
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_CHECKED_WHOLE_RESOURCE_ORACLE ?? join(import.meta.dir, ".native-oracle");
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
    facts = checkedWholeBodyFacts(checked.cells.typed_module_graph, inputs.entry_path) as ModuleFacts;
  }
  checkCompleteness(facts, inputs.entry_path, counts);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
} finally {
  await rm(directory, { recursive: true, force: true });
}
