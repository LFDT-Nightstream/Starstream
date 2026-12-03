import { deepStrictEqual, strictEqual } from "node:assert";
import { basename, join } from "node:path";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { packageDirectory } from "../../../krs-run";

export const fixture = join(packageDirectory, "typecheck/diagnostics-kink/cases/component/duplicate-export-name.star");
export const moduleId = basename(fixture);
export const checkedFile = join(import.meta.dir, "generated/checked-program.json");

type ByteString = { $hex: string };
type CheckedModule = { id: string; program: unknown };
type Graph = { Modules: {
  entries: string[];
  modules: ({ Module: CheckedModule } | { Linked: CheckedModule } | { Wasm: unknown })[];
} };

export async function checkedProgram(source: ByteString, id = moduleId) {
  const graph = elaborateGraph(await loadFixtureGraph({
    source, entry_path: id, workspace: false, fixture_paths: [], fixture_sources: [],
  })) as Graph;
  deepStrictEqual(graph.Modules.entries, [id]);
  strictEqual(graph.Modules.modules.length, 1);
  const [node] = graph.Modules.modules;
  if (!node || "Wasm" in node) throw new Error("Expected one checked source module");
  const module = "Module" in node ? node.Module : node.Linked;
  strictEqual(module.id, id);
  return module.program;
}

if (import.meta.main) {
  const [mode, ...extra] = Bun.argv.slice(2);
  if (extra.length || (mode !== undefined && mode !== "--check")) {
    throw new Error("Usage: bun prepare.ts [--check]");
  }
  const source = { $hex: Buffer.from(await Bun.file(fixture).arrayBuffer()).toString("hex") };
  const program = JSON.stringify(await checkedProgram(source), null, 2) + "\n";
  if (mode === "--check") {
    strictEqual(await Bun.file(checkedFile).text(), program, "The checked fixture needs regeneration");
  } else {
    await Bun.write(checkedFile, program);
  }
}
