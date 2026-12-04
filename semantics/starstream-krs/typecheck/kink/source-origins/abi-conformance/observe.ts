import assert from "node:assert/strict";
import { resolve } from "node:path";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { locatedSourceParser, type DeclarationOrigin } from "../../../../syntax/provenance/parse";
import { checkGraph } from "../../../run";

type Span = { module: string; start: number; end: number };
type DeclaredMethod = {
  module: string;
  abi: { Declared: { module: string; name: string; kind: "Abi" } };
  method: string;
};
type AbiArity = DeclaredMethod & {
  expected: number;
  found: number;
};
type Diagnostic =
  | { AbiMethodReturn: DeclaredMethod }
  | { At: {
      diagnostic: { AbiMethodArity: AbiArity } | { Body: { module: string; reason: "abi-method-not-found" } };
      origin: { Span: Span };
    } };
type Observation =
  | { reason: "abi-method-not-found"; code: "E0048"; primary: Span }
  | { reason: "return-mismatch"; code: "E0009"; primary: Span }
  | { reason: "call-argument-count"; code: "E0030"; expected: number; found: number; primary: Span; declared: Span };

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: WorkspaceFixture & { test_name?: string; test_suite?: string };
};
assert.equal(request.protocol, "kink-implementation/6");
const inputs = { ...request.inputs, fixture_paths: [], fixture_sources: [] };
const source = Buffer.from(inputs.source.$hex, "hex");
if (inputs.test_name) {
  assert.equal(inputs.test_suite, "starstream-to-wasm/inputs");
  assert.equal(inputs.test_name, "utxo_impl_abi_err.star");
  assert.equal(inputs.entry_path, inputs.test_name);
  const pinned = Bun.spawnSync(["git", "show",
    "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a:starstream-to-wasm/tests/inputs/utxo_impl_abi_err.star",
  ], { cwd: resolve(import.meta.dir, "../../../../../..") });
  assert.equal(pinned.exitCode, 0, pinned.stderr.toString());
  assert.deepEqual(source, pinned.stdout);
}

const diagnostics = await withWorkspaceFixture(inputs, (root, entry): Observation[] => {
  if (Bun.argv.includes("--native")) {
    const native = Bun.env.STARSTREAM_NATIVE_ORIGIN_ORACLE;
    assert.ok(native, "Set STARSTREAM_NATIVE_ORIGIN_ORACLE to the pinned compiler observer");
    const result = Bun.spawnSync([native, root, entry]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString()) as Observation[];
  }

  const bridge = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  assert.ok(bridge && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR");
  const declarations = new Map<string, DeclarationOrigin[]>();
  const parse = locatedSourceParser(bridge, ir, (module, found) => declarations.set(module, found));
  const checked = checkGraph(loadModuleGraph(entry, root, parse));
  const diagnostics = checked.cells.module_diagnostics as Diagnostic[];
  assert.equal(checked.class, "refused");
  assert.equal(checked.cells.outcome, "rejected");
  assert.deepEqual(checked.cells.typed_module_graph, { Modules: { entries: [], modules: [] } });
  function declaredMethod({ abi: { Declared: { module, kind, name } }, method }: DeclaredMethod): Span {
    assert.equal(kind, "Abi");
    const abi = declarations.get(module)?.filter(item => item.kind === kind && item.name === name);
    assert.equal(abi?.length, 1, `Expected one ABI declaration for ${module}::${name}`);
    const methods = abi?.[0]?.methods?.filter(item => item.name === method);
    assert.ok(methods?.length === 1, `Expected one method ${method} in ${module}::${name}`);
    const [{ start, end }] = methods;
    return { module, start, end };
  }
  const projected = diagnostics.map((diagnostic): Observation => {
    if ("AbiMethodReturn" in diagnostic) {
      assert.equal(diagnostic.AbiMethodReturn.module, inputs.entry_path);
      return { reason: "return-mismatch", code: "E0009", primary: declaredMethod(diagnostic.AbiMethodReturn) };
    }
    const { diagnostic: problem, origin: { Span: primary } } = diagnostic.At;
    if ("Body" in problem) {
      assert.equal(problem.Body.module, primary.module);
      assert.equal(problem.Body.reason, "abi-method-not-found");
      return { reason: "abi-method-not-found", code: "E0048", primary };
    }
    const arity = problem.AbiMethodArity;
    assert.equal(arity.module, primary.module);
    return { reason: "call-argument-count", code: "E0030", expected: arity.expected, found: arity.found,
      primary, declared: declaredMethod(arity) };
  });
  assert.equal(projected[0]?.reason, checked.reason);
  return projected;
});

function label({ module, start, end }: Span) {
  assert.equal(module, inputs.entry_path);
  assert.ok(start >= 0 && start < end && end <= source.length);
  const text = new TextDecoder("utf-8", { fatal: true }).decode(source.subarray(start, end));
  return { module, start, end, text };
}

const observation = diagnostics.map(diagnostic => {
  if (diagnostic.reason !== "call-argument-count") {
    return { reason: diagnostic.reason, code: diagnostic.code, primary: label(diagnostic.primary) };
  }
  return { reason: diagnostic.reason, code: diagnostic.code, expected: diagnostic.expected, found: diagnostic.found,
    primary: label(diagnostic.primary), declared: label(diagnostic.declared) };
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
