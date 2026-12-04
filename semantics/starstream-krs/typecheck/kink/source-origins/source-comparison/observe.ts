import assert from "node:assert/strict";
import { resolve } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { locatedSourceParser, type DeclarationOrigin } from "../../../../syntax/provenance/parse";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Span = { module: string; start: number; end: number };
type DeclarationId = { Declared: { module: string; kind: DeclarationOrigin["kind"]; name: string } };
type ArgumentMismatch = {
  module: string; position: number; callee: { Local: { declaration: DeclarationId } } | { Coordinator: { declaration: DeclarationId } };
};
type Diagnostic = { At: {
  diagnostic: { Body: { module: string; reason: string } } | { ArgumentMismatch: ArgumentMismatch };
  origin: { Span: Span };
} };
type LocatedDiagnostic = { reason: "unsigned-negation"; primary: Span }
  | { reason: "unbound-name"; code: "E0001"; primary: Span }
  | { reason: "call-argument-type"; primary: Span; position: number; parameter: Span };
const starstreamRevision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: WorkspaceFixture & { test_name?: string; test_suite?: string };
};
assert.equal(request.protocol, "kink-implementation/6");
const inputs = { ...request.inputs,
  fixture_paths: request.inputs.fixture_paths ?? [], fixture_sources: request.inputs.fixture_sources ?? [],
};
const sources = new Map([[inputs.entry_path, inputs.source], ...inputs.fixture_paths.map((path, index) =>
  [path, inputs.fixture_sources[index]] as const,
)]);

if (inputs.test_name) {
  const fixtures: Record<string, Record<string, string>> = {
    "starstream-to-wasm/multifile::helper_type_error_names_helper": {
      "main.star": "starstream-to-wasm/tests/multifile/helper_type_error/main.star",
      "helpers/negate.star": "starstream-to-wasm/tests/multifile/helper_type_error/helpers/negate.star",
    },
    "starstream-to-wasm/snapshots::multifile": {
      "main.star": "starstream-to-wasm/tests/multifile/cross_file_argument_label/main.star",
      "helpers/flags.star": "starstream-to-wasm/tests/multifile/cross_file_argument_label/helpers/flags.star",
    },
    "starstream-to-wasm/inputs::utxo_storage_err.star": {
      "utxo_storage_err.star": "starstream-to-wasm/tests/inputs/utxo_storage_err.star",
    },
  };
  const original = fixtures[`${inputs.test_suite}::${inputs.test_name}`];
  assert.ok(original, inputs.test_name);
  assert.deepEqual([...sources.keys()], Object.keys(original));
  const repository = resolve(import.meta.dir, "../../../../../..");
  for (const [path, bytes] of sources) {
    const pinned = Bun.spawnSync(["git", "show", `${starstreamRevision}:${original[path]}`], { cwd: repository });
    assert.equal(pinned.exitCode, 0, pinned.stderr.toString());
    assert.deepEqual(pinned.stdout, Buffer.from(bytes.$hex, "hex"), path);
  }
}

const diagnostics = await withWorkspaceFixture(inputs, (root, entry): LocatedDiagnostic[] => {
  if (Bun.argv.includes("--native")) {
    const native = Bun.env.STARSTREAM_NATIVE_ORIGIN_ORACLE;
    assert.ok(native, "Set STARSTREAM_NATIVE_ORIGIN_ORACLE to the pinned compiler observer");
    const result = Bun.spawnSync([native, root, entry]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString());
  }
  const bridge = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  assert.ok(bridge && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR for the pinned syntax observer");
  const declarations = new Map<string, DeclarationOrigin[]>();
  const parse = locatedSourceParser(bridge, ir, (module, found) => declarations.set(module, found));
  const checked = checkGraph(loadModuleGraph(entry, root, parse));
  const diagnostics = checked.cells.module_diagnostics as Diagnostic[];
  assert.equal(checked.class, diagnostics.length ? "refused" : "finished");
  const observed: LocatedDiagnostic[] = diagnostics.map(({ At: { diagnostic, origin: { Span: primary } } }) => {
    if ("Body" in diagnostic) {
      assert.equal(diagnostic.Body.module, primary.module);
      if (diagnostic.Body.reason === "unbound-name") {
        return { reason: "unbound-name", code: "E0001", primary };
      }
      assert.equal(diagnostic.Body.reason, "unsigned-negation");
      return { reason: "unsigned-negation", primary };
    }
    const { module, callee, position } = diagnostic.ArgumentMismatch;
    assert.equal(module, primary.module);
    const { declaration: { Declared: target } } = "Local" in callee ? callee.Local : callee.Coordinator;
    const matches = declarations.get(target.module)?.filter(({ kind, name }) => kind === target.kind && name === target.name);
    assert.equal(matches?.length, 1, `Expected one declaration for ${target.module} ${target.kind} ${target.name}`);
    const range = matches?.[0]?.parameters?.[position - 1];
    assert.ok(range, `Missing declaration parameter ${position} of ${target.name}`);
    const [start, end] = range;
    return { reason: "call-argument-type", primary, position, parameter: { module: target.module, start, end } };
  });
  if (observed.length) assert.equal(checked.reason, observed[0].reason);
  return observed;
});

function sourceText({ module, start, end }: Span) {
  const source = sources.get(module);
  assert.ok(source, module);
  const bytes = Buffer.from(source.$hex, "hex");
  assert.ok(start >= 0 && start < end && end <= bytes.length);
  return new TextDecoder("utf-8", { fatal: true }).decode(bytes.subarray(start, end));
}

const observations = diagnostics.map(diagnostic => {
  const { primary: { module, start, end }, reason } = diagnostic;
  const primary = { module, reason, start, end, text: sourceText(diagnostic.primary) };
  if (diagnostic.reason === "unsigned-negation") return primary;
  if (diagnostic.reason === "unbound-name") return { ...primary, code: diagnostic.code };
  const { module: parameterModule, start: parameterStart, end: parameterEnd } = diagnostic.parameter;
  const parameter = { module: parameterModule, start: parameterStart, end: parameterEnd, text: sourceText(diagnostic.parameter) };
  return { ...primary, position: diagnostic.position, parameter };
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observations) }, readings: [] }));
