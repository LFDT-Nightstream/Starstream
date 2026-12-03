import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import type { WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";

const workspace = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../.."));
const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, "main.star");
assert.equal(inputs.workspace, true);
assert.deepEqual(inputs.fixture_paths, ["defs.star"]);
assert.equal(inputs.fixture_sources.length, 1);
const provider = Buffer.from(inputs.fixture_sources[0].$hex, "hex");
assert.equal(new Bun.CryptoHasher("sha256").update(provider).digest("hex"),
  "46929bc672edbecab6f31dab8df52a857230e0bb5ae0d699011367b4c346c826");

const namedControl = join(import.meta.dir, "../module-diagnostics/fixtures/named-event-effect.star");
const cases = {
  "named-control": namedControl,
  "hidden-effect": join(import.meta.dir, "fixtures/hidden-effect.star"),
  "qualified-emit": join(import.meta.dir, "fixtures/qualified-emit.star"),
  "qualified-raise": join(import.meta.dir, "fixtures/qualified-raise.star"),
  "qualified-handler": join(import.meta.dir, "fixtures/qualified-handler.star"),
  "ordinary-qualified-call": join(import.meta.dir, "fixtures/ordinary-qualified-call.star"),
  "known-non-effect": join(import.meta.dir, "fixtures/known-non-effect.star"),
  "unknown-effect-member": join(import.meta.dir, "fixtures/unknown-effect-member.star"),
  "raise-unit": join(import.meta.dir, "fixtures/raise-unit.star"),
  "emit-unit": join(import.meta.dir, "fixtures/emit-unit.star"),
  "with-unit": join(import.meta.dir, "fixtures/with-unit.star"),
  "raise-tuple": join(import.meta.dir, "fixtures/raise-tuple.star"),
  "emit-tuple": join(import.meta.dir, "fixtures/emit-tuple.star"),
  "with-tuple": join(import.meta.dir, "fixtures/with-tuple.star"),
  "raise-missing": join(import.meta.dir, "fixtures/raise-missing.star"),
  "emit-missing": join(import.meta.dir, "fixtures/emit-missing.star"),
  "with-missing": join(import.meta.dir, "fixtures/with-missing.star"),
  "ordinary-unit": join(import.meta.dir, "fixtures/ordinary-unit.star"),
  "ordinary-tuple": join(import.meta.dir, "fixtures/ordinary-tuple.star"),
  "qualified-unit-value": join(import.meta.dir, "fixtures/qualified-unit-value.star"),
  "qualified-missing-value": join(import.meta.dir, "fixtures/qualified-missing-value.star"),
  "qualified-bare-tuple-typed": join(import.meta.dir, "fixtures/qualified-bare-tuple-typed.star"),
  "qualified-missing-owner-value": join(import.meta.dir, "fixtures/qualified-missing-owner-value.star"),
  "bare-unit-absent-namespace": join(import.meta.dir, "fixtures/bare-unit-absent-namespace.star"),
};
const sources = await Promise.all(Object.entries(cases).map(async ([id, path]) => {
  return { id, bytes: await Bun.file(path).bytes() };
}));
const matches = sources.filter(({ bytes }) => Buffer.from(bytes).equals(Buffer.from(inputs.source.$hex, "hex")));
assert.equal(matches.length, 1);
const [{ id }] = matches;

type Node = Record<string, unknown>;
function collect(tree: unknown, tag: string): unknown[] {
  if (tree === null || typeof tree !== "object") return [];
  if (Array.isArray(tree)) return tree.flatMap(value => collect(value, tag));
  return Object.entries(tree).flatMap(([key, value]) => key === tag ? [value] : collect(value, tag));
}

function verifyTargets(graph: unknown) {
  const { Modules: { modules } } = graph as { Modules: { modules: Array<{
    Module?: { id: string; program: { Definitions: { definitions: unknown[] } } };
    Linked?: { id: string; program: { Definitions: { definitions: unknown[] } } };
  }> } };
  const entry = modules.map(({ Module, Linked }) => Linked ?? Module).find(node => node?.id === inputs.entry_path);
  assert.ok(entry);
  const scripts = collect(entry.program.Definitions.definitions, "Script") as Node[];
  const script = scripts.find(({ name }) => name === "run");
  assert.ok(script);
  if (id === "named-control" || id === "qualified-emit") {
    assert.deepEqual(collect(script.body, "Emit"), [{
      event: { AbiEvent: { module: "defs.star", abi: "Events", name: "Ping" } },
      arguments: [{ Disclose: { value: { Integer: { ty: "I64", value: 1 } } } }],
    }]);
  }
  const effect = { Abi: { abi: "events", name: "ask" } };
  if (id === "named-control" || id === "qualified-raise" || id === "qualified-handler") {
    assert.deepEqual(collect(script.body, "Raise"), [{ arguments: [], effect, result: "I64" }]);
  }
  if (id === "qualified-handler") {
    const clauses = collect(script.body, "Clause") as Node[];
    assert.equal(clauses.length, 1);
    const [{ body, ...signature }] = clauses;
    assert.deepEqual(signature, { effect, parameters: [], result: "I64" });
    assert.deepEqual(body, { Tail: { value: { Integer: { ty: "I64", value: 7 } } } });
  }
  if (id === "ordinary-unit" || id === "ordinary-tuple" || id === "qualified-unit-value") {
    const tuple = id === "ordinary-tuple";
    assert.deepEqual(collect(script.body, "Variant"), [{
      index: tuple ? 1 : 0,
      fields: tuple ? [{ Integer: { ty: "I64", value: 3 } }] : [],
      ty: { Enum: { representation: "Variant", variants: [
        { Case: { name: "Red", payload: "Unit" } },
        { Case: { name: "Rgb", payload: { Tuple: { members: { More: { head: "I64", rest: "End" } } } } } },
      ] } },
    }]);
  }
  if (id === "ordinary-qualified-call") {
    const calls = collect(script.body, "Call") as Node[];
    assert.equal(calls.length, 1);
    const [{ callee, result, arguments: args }] = calls;
    assert.deepEqual(callee, {
      Local: { declaration: { Declared: { module: "defs.star", kind: "Helper", name: "answer" } } },
    });
    assert.equal(result, "I64");
    assert.deepEqual(args, []);
  }
}

let diagnostic: string;
if (Bun.argv[2] === "--native") {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(workspace, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--graph-check"], { stdin: Buffer.from(request), stderr: "pipe", stdout: "pipe" });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const report = JSON.parse(result.stdout.toString()) as { end: string; refused?: { reason: string } };
  if (report.end === "final") {
    diagnostic = "accepted";
  } else {
    assert.equal(report.end, "rejected");
    assert.ok(report.refused?.reason);
    diagnostic = report.refused.reason;
  }
} else {
  const [{ loadFixtureGraph }, { checkGraph }] = await Promise.all([
    import(join(workspace, "syntax/kink/workspace-fixture.ts")) as Promise<typeof import("../../../../syntax/kink/workspace-fixture")>,
    import(join(workspace, "typecheck/run.ts")) as Promise<typeof import("../../../run")>,
  ]);
  const report = checkGraph(await loadFixtureGraph(inputs));
  if (report.class === "finished") {
    assert.equal(report.cells.outcome, "completed");
    verifyTargets(report.cells.typed_module_graph);
    diagnostic = "accepted";
  } else {
    assert.equal(report.class, "refused");
    assert.equal(report.cells.outcome, "rejected");
    const codes = new Map([
      ["unbound-name", "E0001"], ["unknown-event", "E0001"], ["assignment-mismatch", "E0003"],
      ["unknown-namespace", "E0017"], ["not-callable", "E0029"],
      ["raise-not-required", "E0038"], ["emit-not-required", "E0038"], ["with-requires-effect", "E0041"],
    ]);
    const code = codes.get(report.reason ?? "");
    assert.ok(code, `Unmapped checker rejection ${report.reason}`);
    if (report.reason === "unknown-namespace") {
      const namespace = id === "qualified-missing-owner-value" ? "Shade" : "absent";
      assert.deepEqual(report.cells.module_diagnostics, [{ UnknownNamespace: { module: inputs.entry_path, name: namespace } }]);
    } else {
      assert.deepEqual(report.cells.module_diagnostics, [{ Body: { module: inputs.entry_path, reason: report.reason } }]);
    }
    diagnostic = `type:entry:${code}`;
  }
}

const expected: Partial<Record<string, string>> = {
  "hidden-effect": "type:entry:E0001",
  "known-non-effect": "type:entry:E0038",
  "unknown-effect-member": "type:entry:E0001",
  "raise-unit": "type:entry:E0029",
  "emit-unit": "type:entry:E0029",
  "with-unit": "type:entry:E0029",
  "raise-tuple": "type:entry:E0038",
  "emit-tuple": "type:entry:E0038",
  "with-tuple": "type:entry:E0041",
  "raise-missing": "type:entry:E0001",
  "emit-missing": "type:entry:E0001",
  "with-missing": "type:entry:E0001",
  "qualified-missing-value": "type:entry:E0001",
  "qualified-bare-tuple-typed": "type:entry:E0003",
  "qualified-missing-owner-value": "type:entry:E0017",
  "bare-unit-absent-namespace": "type:entry:E0017",
};
assert.equal(diagnostic, expected[id] ?? "accepted");
const diagnostics = diagnostic === "accepted" ? [] : [{ Body: { module: inputs.entry_path, reason: diagnostic } }];
console.log(JSON.stringify({ end: "final", cells: { diagnostics }, readings: [] }));
