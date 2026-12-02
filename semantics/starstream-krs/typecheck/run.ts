import { parseExactJson, runDefinition } from "../krs-run";
import { parseSource } from "../syntax/run";
import { loadModuleGraph } from "../syntax/module-graph";

function witInput(catalog: unknown): string[] {
  return catalog === undefined ? [] : ["--input", `WIT_BINDINGS=${JSON.stringify(catalog)}`];
}

export function elaborateAst(ast: unknown, catalog?: unknown): unknown {
  const typed = runDefinition("starstream-typecheck", "main", "--input", `PGM=${JSON.stringify(ast)}`, ...witInput(catalog));
  if (typed.class !== "finished" || typed.cells.typed_program === undefined) {
    throw new Error(`Typed artifact unavailable (${typed.reason ?? typed.class})`);
  }
  return typed.cells.typed_program;
}

export function checkedProgram(source: string, catalog?: unknown): unknown {
  return elaborateAst(parseSource(source), catalog);
}

export function elaborateGraph(graph: unknown, catalog?: unknown): unknown {
  const typed = runDefinition("starstream-typecheck", "graph", "--input", `PGM=${JSON.stringify(graph)}`, ...witInput(catalog));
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
