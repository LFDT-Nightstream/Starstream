import { readFileSync, readdirSync, realpathSync } from "node:fs";
import { dirname, extname, join, relative, resolve } from "node:path";
import { parseSource, SourceParseError } from "./run";

export type Ast = string | Record<string, unknown>;
export type ParseModuleSource = (file: string, id: string) => Ast;
type SourceModule = {
  Module: { id: string; source: Ast; imports: { $map: [string, string][] } };
};
type WasmModule = { Wasm: { id: string; bytes: { $hex: string } } };
type ModuleNode = SourceModule | WasmModule;
export type SourceModuleGraph = { Modules: { modules: ModuleNode[]; entries: string[] } };
type LoadedContents = { kind: "source"; ast: Ast } | { kind: "wasm"; bytes: Buffer };
type LoadingModule = {
  index: number;
  file: string;
  id: string;
  contents?: LoadedContents;
  imports: Map<string, LoadingModule>;
};

export type ModuleGraphDiagnostic =
  | { kind: "read" | "unknown-extension"; path: string; importer: number | null }
  | { kind: "non-relative"; path: string; importer: number }
  | { kind: "parse"; path: string }
  | { kind: "cycle"; chain: string[] };

export class ModuleGraphError extends Error {
  constructor(readonly diagnostics: ModuleGraphDiagnostic[]) {
    super(diagnostics.map(diagnostic => {
      switch (diagnostic.kind) {
        case "read": return `Cannot read Starstream module ${diagnostic.path}`;
        case "unknown-extension": return `Unsupported module artifact ${diagnostic.path}`;
        case "non-relative": return `Starstream import requires a relative path: ${diagnostic.path}`;
        case "parse": return `Failed to parse Starstream module ${diagnostic.path}`;
        case "cycle": return `Cyclic Starstream import: ${diagnostic.chain.join(" → ")}`;
      }
    }).join("\n"));
  }
}

function* declarations(ast: Ast): Generator<Ast> {
  let remaining = ast;
  while (typeof remaining === "object" && "More" in remaining) {
    const { head, rest } = remaining.More as { head: Ast; rest: Ast };
    yield head;
    remaining = rest;
  }
  if (remaining !== "Empty") yield remaining;
}

export function* importPaths(ast: Ast): Generator<string> {
  for (const declaration of declarations(ast)) {
    if (typeof declaration === "string") continue;
    const imported = declaration.ImportDependency ?? declaration.ImportNames ?? declaration.ImportNamespace;
    if (imported !== undefined) {
      yield (imported as { path: string }).path;
    }
  }
}

export function declaresContract(ast: Ast): boolean {
  for (const declaration of declarations(ast)) {
    if (declaration === "Contract") return true;
  }
  return false;
}

export function loadModuleGraph(entryFile: string, workspaceRoot?: string, parse?: ParseModuleSource) {
  let entry: string;
  try {
    entry = realpathSync(entryFile);
  } catch {
    const root = workspaceRoot ?? dirname(resolve(entryFile));
    throw new ModuleGraphError([{ kind: "read", path: relative(root, entryFile), importer: null }]);
  }
  const root = workspaceRoot === undefined ? dirname(entry) : realpathSync(workspaceRoot);
  return assembleGraph(root, [entry], entry, parse);
}

function* workspaceSources(dir: string): Generator<string> {
  const entries = readdirSync(dir, { withFileTypes: true })
    .filter(({ name }) => !name.startsWith(".") && !["artifacts", "target", "node_modules"].includes(name))
    .sort((a, b) => Buffer.compare(Buffer.from(a.name), Buffer.from(b.name)));
  for (const entry of entries) {
    const path = join(dir, entry.name);
    if (entry.isDirectory()) yield* workspaceSources(path);
    if (entry.isFile() && extname(entry.name) === ".star") yield path;
  }
}

export function loadWorkspaceGraph(directory: string, parse?: ParseModuleSource) {
  const root = realpathSync(directory);
  return assembleGraph(root, workspaceSources(root), undefined, parse);
}

function assembleGraph(
  root: string,
  sources: Iterable<string>,
  singleEntry?: string,
  parse: ParseModuleSource = file => parseSource(file) as Ast,
): SourceModuleGraph {
  const modules: LoadingModule[] = [];
  const byFile = new Map<string, LoadingModule>();
  const diagnostics: ModuleGraphDiagnostic[] = [];
  const moduleId = (path: string) => relative(root, path);

  function canonicalize(file: string, importer: number | null) {
    try {
      return realpathSync(file);
    } catch {
      diagnostics.push({ kind: "read", path: moduleId(file), importer });
      return undefined;
    }
  }

  function load(file: string, importer: number | null): LoadingModule {
    const known = byFile.get(file);
    if (known !== undefined) return known;
    const id = moduleId(file);
    const module: LoadingModule = { index: modules.length, file, id, imports: new Map() };
    modules.push(module);
    byFile.set(file, module);
    switch (extname(file)) {
      case ".star":
        try {
          module.contents = { kind: "source", ast: parse(file, id) };
        } catch (error) {
          if (!(error instanceof SourceParseError)) throw error;
          diagnostics.push({ kind: "parse", path: id });
        }
        break;
      case ".wasm":
        try {
          module.contents = { kind: "wasm", bytes: readFileSync(file) };
        } catch {
          diagnostics.push({ kind: "read", path: id, importer });
        }
        break;
      default:
        diagnostics.push({ kind: "unknown-extension", path: id, importer });
        break;
    }
    return module;
  }

  for (const source of sources) {
    const file = canonicalize(source, null);
    if (file !== undefined) load(file, null);
  }
  // Resolving imports can append modules outside the scan root.
  for (const module of modules) {
    if (module.contents?.kind !== "source") continue;
    for (const path of importPaths(module.contents.ast)) {
      if (!path.startsWith("./") && !path.startsWith("../")) {
        diagnostics.push({ kind: "non-relative", path, importer: module.index });
        continue;
      }
      const file = canonicalize(resolve(dirname(module.file), path), module.index);
      if (file !== undefined) module.imports.set(path, load(file, module.index));
    }
  }
  if (diagnostics.length > 0) throw new ModuleGraphError(diagnostics);

  // Preserve explicit binary entries so the graph checker can diagnose them.
  const entries = modules.filter(module => singleEntry === undefined
    ? module.contents?.kind === "source" && declaresContract(module.contents.ast)
    : module.file === singleEntry);
  const ordered = topologicalOrder([...entries, ...modules]).map(({ id, contents, imports }): ModuleNode => {
    if (contents?.kind === "wasm") return { Wasm: { id, bytes: { $hex: contents.bytes.toString("hex") } } };
    if (contents?.kind !== "source") throw new Error(`Module ${id} has no contents`);
    return {
      Module: { id, source: contents.ast, imports: { $map: [...imports].map(([path, target]) => [path, target.id]) } },
    };
  });
  return { Modules: { modules: ordered, entries: entries.map(module => module.id) } };
}

function topologicalOrder(roots: LoadingModule[]): LoadingModule[] {
  const result: LoadingModule[] = [];
  const done = new Set<LoadingModule>();
  const active = new Map<LoadingModule, number>();
  const stack: { module: LoadingModule; imports: IterableIterator<LoadingModule> }[] = [];

  function push(module: LoadingModule) {
    active.set(module, stack.length);
    stack.push({ module, imports: module.imports.values() });
  }

  for (const root of roots) {
    if (done.has(root)) continue;
    push(root);
    while (stack.length > 0) {
      const { module, imports } = stack[stack.length - 1];
      const next = imports.next();
      if (next.done) {
        stack.pop();
        active.delete(module);
        done.add(module);
        result.push(module);
        continue;
      }
      const target = next.value;
      const alreadyActive = active.get(target);
      if (alreadyActive !== undefined) {
        const chain = [...stack.slice(alreadyActive).map(({ module }) => module.id), target.id];
        throw new ModuleGraphError([{ kind: "cycle", chain }]);
      }
      if (!done.has(target)) push(target);
    }
  }
  return result;
}

if (import.meta.main) {
  const args = Bun.argv.slice(2);
  if (args.length === 2 && args[0] === "--workspace") {
    console.log(JSON.stringify(loadWorkspaceGraph(args[1]), null, 2));
  } else if (args.length === 1 && !args[0].startsWith("--")) {
    console.log(JSON.stringify(loadModuleGraph(args[0]), null, 2));
  } else {
    throw new Error("Usage: bun syntax/module-graph.ts <entry.star> | --workspace <directory>");
  }
}
