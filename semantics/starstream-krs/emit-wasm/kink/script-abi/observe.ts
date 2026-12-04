import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join, resolve } from "node:path";
import { parseExactJson, runDefinition } from "../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { locatedSourceParser, type DeclarationOrigin } from "../../../syntax/provenance/parse";
import { elaborateGraph } from "../../../typecheck/run";

type Diagnostic = { kind: "too-many-flat-parameters"; module: string; declaration: string; range: [number, number] };
type AbiDiagnostic = { TooManyFlatParameters: { module: string; declaration: string; count: number } };
type Inputs = WorkspaceFixture & { test_name?: string; test_suite?: string };

function checkOriginal(inputs: Inputs) {
  if (!inputs.test_name) return;
  strictEqual(inputs.test_name, "helper_codegen_error_names_helper");
  strictEqual(inputs.test_suite, "starstream-to-wasm/multifile");
  deepStrictEqual([inputs.entry_path, ...inputs.fixture_paths], ["main.star", "helpers/wide.star"]);
  const repository = resolve(import.meta.dir, "../../../../..");
  const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
  const fixture = "starstream-to-wasm/tests/multifile/helper_codegen_error";
  const sources = [inputs.source, ...inputs.fixture_sources];
  for (const [index, file] of [inputs.entry_path, ...inputs.fixture_paths].entries()) {
    const original = Bun.spawnSync(["git", "show", `${revision}:${fixture}/${file}`], { cwd: repository });
    strictEqual(original.exitCode, 0, original.stderr.toString());
    deepStrictEqual(original.stdout, Buffer.from(sources[index].$hex, "hex"), file);
  }
}

async function native(inputs: WorkspaceFixture): Promise<Diagnostic[]> {
  const program = Bun.env.STARSTREAM_SCRIPT_ABI_ORACLE ?? join(import.meta.dir, ".native-oracle");
  return withWorkspaceFixture(inputs, (root, entry) => {
    const result = Bun.spawnSync([program, root, entry]);
    strictEqual(result.exitCode, 0, result.stderr.toString());
    const diagnostics = parseExactJson(result.stdout.toString()) as Diagnostic[];
    return diagnostics.map(({ kind, module, declaration, range }) => ({ kind, module, declaration, range }));
  });
}

async function krs(inputs: WorkspaceFixture): Promise<Diagnostic[]> {
  const bridge = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  ok(bridge && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR for the pinned syntax observer");
  const declarations = new Map<string, DeclarationOrigin[]>();
  const parse = locatedSourceParser(bridge, ir, (module, found) => declarations.set(module, found));
  const graph = elaborateGraph(await loadFixtureGraph(inputs, parse));
  const result = runDefinition("starstream-emit-wasm", "script-abi", "--input", `PGM=${JSON.stringify(graph)}`,
    "--input", `ENTRY=${JSON.stringify(inputs.entry_path)}`);
  strictEqual(result.class, "finished", result.reason);
  return (result.cells.diagnostics as AbiDiagnostic[]).map(({ TooManyFlatParameters: { module, declaration } }) => {
    const names = declarations.get(module)?.filter(({ kind, name }) => kind === "Coordinator" && name === declaration);
    ok(names?.length === 1, `Expected one script declaration named ${declaration} in ${module}`);
    const [{ start, end }] = names;
    return { kind: "too-many-flat-parameters", module, declaration, range: [start, end] };
  });
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
strictEqual(protocol, "kink-implementation/6");
checkOriginal(inputs);
const diagnostics = Bun.argv[2] === "--native" ? await native(inputs) : await krs(inputs);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostics) }, readings: [] }));
