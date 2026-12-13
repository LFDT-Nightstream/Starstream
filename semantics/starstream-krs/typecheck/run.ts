import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { parseExactJson, runDefinition } from "../krs-run";
import { parseSource } from "../syntax/run";
import { loadModuleGraph } from "../syntax/module-graph";
import { stringifyGraphInput } from "./match-arms-input";
import { wasmExports } from "./wasm-exports";

function witCatalog(catalog: unknown) {
  return typeof catalog === "object" && catalog !== null && "$map" in catalog
    && Array.isArray(catalog.$map)
    ? { $map: (catalog.$map as [StringTerm, unknown][]).map(([name, signature]) => [stringTerm(name), signature]) }
    : catalog;
}

function witInput(catalog: unknown): string[] {
  return catalog === undefined ? [] : ["--input", `WIT_BINDINGS=${JSON.stringify(witCatalog(catalog))}`];
}

export function checkAst(ast: unknown, catalog?: unknown) {
  return runDefinition("starstream-typecheck", "main", "--input", `PGM=${JSON.stringify(ast)}`, ...witInput(catalog));
}

export function elaborateAst(ast: unknown, catalog?: unknown): unknown {
  const typed = checkAst(ast, catalog);
  if (typed.class !== "finished" || typed.cells.typed_program === undefined) {
    throw new Error(`Typed artifact unavailable (${typed.reason ?? typed.class})`);
  }
  return typed.cells.typed_program;
}

export function checkedProgram(source: string, catalog?: unknown): unknown {
  return elaborateAst(parseSource(source), catalog);
}

type StringTerm = string | { $string: string };
type SourceModule = {
  Module: { id: string; source: unknown; imports: { $map: [StringTerm, StringTerm][] } };
};
type WasmModule = { Wasm: { id: string; bytes: { $hex: string } } };
type SourceGraph = { Modules: { entries: StringTerm[]; modules: (SourceModule | WasmModule)[] } };

function stringTerm(value: StringTerm): { $string: string } {
  return typeof value === "string" ? { $string: value } : value;
}

export function encodeGraphInput(graph: unknown) {
  const { Modules: { entries, modules } } = graph as SourceGraph;
  // The KRS term decoder requires explicit strings inside nested K collections.
  return {
    Modules: {
      entries: entries.map(stringTerm),
      modules: modules.map((module) => "Wasm" in module ? module : ({ Module: {
        ...module.Module,
        imports: { $map: module.Module.imports.$map.map(([path, target]) => [stringTerm(path), stringTerm(target)]) },
      } })),
    },
  };
}

export function checkGraph(graph: unknown, catalog?: unknown) {
  const input = encodeGraphInput(graph);
  const { Modules: { modules } } = input;
  const entries = new Set(input.Modules.entries.map(entry => entry.$string));
  const binaryExports = modules.flatMap((module) => {
    if (!("Wasm" in module)) return [];
    const { id, bytes } = module.Wasm;
    // Entry rejection precedes WIT discovery, which only applies to dependencies.
    if (entries.has(id)) return [];
    return [[stringTerm(id), { $list: wasmExports(Buffer.from(bytes.$hex, "hex")) }] as const];
  });
  let directory: string | undefined;
  let fragments = 0;
  const caseDirectory = () => directory ??= mkdtempSync(join(tmpdir(), "starstream-checked-graph-"));
  const writeFragment = (document: string) => {
    const file = `match-arms-${++fragments}.json`;
    writeFileSync(join(caseDirectory(), file), document);
    return file;
  };

  try {
    if (!modules.some(module => "Wasm" in module)) {
      const program = stringifyGraphInput(input, writeFragment);
      if (!directory) {
        return runDefinition("starstream-typecheck", "graph", "--input", `PGM=${program}`, ...witInput(catalog));
      }
      const path = join(directory, "graph.json");
      writeFileSync(path, JSON.stringify({ inputs: { PGM: parseExactJson(program), WIT_BINDINGS: witCatalog(catalog) } }));
      return runDefinition("starstream-typecheck", "graph", "--case", path);
    }

    // File transport keeps large dependency bytes out of the command line.
    const path = join(caseDirectory(), "graph.json");
    writeFileSync(path, stringifyGraphInput({ inputs: {
      PGM: input, WIT_BINDINGS: witCatalog(catalog), WASM_EXPORTS: { $map: binaryExports },
    } }, writeFragment));
    return runDefinition("starstream-typecheck", "graph", "--case", path);
  } finally {
    if (directory) rmSync(directory, { recursive: true, force: true });
  }
}

export function elaborateGraph(graph: unknown, catalog?: unknown): unknown {
  const typed = checkGraph(graph, catalog);
  if (typed.class !== "finished" || typed.cells.typed_module_graph === undefined) {
    throw new Error(`Typed module graph unavailable (${typed.reason ?? typed.class})`);
  }
  return typed.cells.typed_module_graph;
}

if (import.meta.main) {
  let args = Bun.argv.slice(2);
  let catalog: unknown;
  if (args[0] === "--wit") {
    const file = args[1];
    if (file === undefined) throw new Error("--wit requires a signature catalog path");
    catalog = parseExactJson(await Bun.file(file).text());
    args = args.slice(2);
  }
  const [mode, argument, ...extra] = args;
  if (mode === undefined || extra.length > 0 || (mode !== "--entry" && argument !== undefined) ||
      (mode === "--entry" && argument === undefined)) {
    throw new Error("Usage: bun typecheck/run.ts [--wit <catalog.json>] <source.star> | --ast | --graph | --entry <entry.star>");
  }
  const artifact = mode === "--entry" && argument !== undefined
    ? elaborateGraph(loadModuleGraph(argument), catalog)
    : mode === "--graph"
      ? elaborateGraph(parseExactJson(await Bun.stdin.text()), catalog)
      : mode === "--ast"
        ? elaborateAst(parseExactJson(await Bun.stdin.text()), catalog)
        : checkedProgram(mode, catalog);
  console.log(JSON.stringify(artifact, null, 2));
}
