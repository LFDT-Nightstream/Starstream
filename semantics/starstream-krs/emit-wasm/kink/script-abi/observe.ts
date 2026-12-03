import { strictEqual } from "node:assert";
import { join } from "node:path";
import { parseExactJson, runDefinition } from "../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";

type Diagnostic = { kind: "too-many-flat-parameters"; module: string; declaration: string };
type AbiDiagnostic = { TooManyFlatParameters: { module: string; declaration: string; count: number } };

async function native(inputs: WorkspaceFixture): Promise<Diagnostic[]> {
  const program = Bun.env.STARSTREAM_SCRIPT_ABI_ORACLE ?? join(import.meta.dir, ".native-oracle");
  return withWorkspaceFixture(inputs, (root, entry) => {
    const result = Bun.spawnSync([program, root, entry]);
    strictEqual(result.exitCode, 0, result.stderr.toString());
    const diagnostics = parseExactJson(result.stdout.toString()) as Diagnostic[];
    return diagnostics.map(({ kind, module, declaration }) => ({ kind, module, declaration }));
  });
}

async function krs(inputs: WorkspaceFixture): Promise<Diagnostic[]> {
  const graph = elaborateGraph(await loadFixtureGraph(inputs));
  const result = runDefinition("starstream-emit-wasm", "script-abi", "--input", `PGM=${JSON.stringify(graph)}`,
    "--input", `ENTRY=${JSON.stringify(inputs.entry_path)}`);
  strictEqual(result.class, "finished", result.reason);
  return (result.cells.diagnostics as AbiDiagnostic[]).map(({ TooManyFlatParameters: { module, declaration } }) => ({
    kind: "too-many-flat-parameters", module, declaration,
  }));
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
strictEqual(protocol, "kink-implementation/6");
const diagnostics = Bun.argv[2] === "--native" ? await native(inputs) : await krs(inputs);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostics) }, readings: [] }));
