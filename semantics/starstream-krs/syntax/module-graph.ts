import { readdirSync, realpathSync } from "node:fs";
import { dirname, extname, join, relative, resolve } from "node:path";
import { parseSource } from "./run";

type Ast = string | Record<string, unknown>;
type SourceModule = {
  Module: { id: string; source: unknown; imports: { $map: [string, string][] } };
};

function* declarations(ast: Ast): Generator<Ast> {
  let remaining = ast;
  while (typeof remaining === "object" && "More" in remaining) {
    const { head, rest } = remaining.More as { head: Ast; rest: Ast };
    yield head;
    remaining = rest;
  }
  yield remaining;
}

function importPaths(ast: Ast): Set<string> {
  const paths = new Set<string>();
  for (const declaration of declarations(ast)) {
    if (typeof declaration === "string") continue;
    const imported = declaration.ImportDependency ?? declaration.ImportNames ?? declaration.ImportNamespace;
    if (imported !== undefined) {
      paths.add((imported as { path: string }).path);
    }
  }
  return paths;
}

export function loadModuleGraph(entryFile: string) {
  const entry = realpathSync(entryFile);
  return assembleGraph(dirname(entry), [entry], entry);
}

function* workspaceSources(dir: string): Generator<string> {
  const entries = readdirSync(dir, { withFileTypes: true })
    .filter(({ name }) => !name.startsWith(".") && !["artifacts", "target", "node_modules"].includes(name))
    .sort((a, b) => a.name < b.name ? -1 : a.name > b.name ? 1 : 0);
  for (const entry of entries) {
    const path = join(dir, entry.name);
    if (entry.isDirectory()) yield* workspaceSources(path);
    if (entry.isFile() && extname(entry.name) === ".star") yield path;
  }
}

export function loadWorkspaceGraph(directory: string) {
  const root = realpathSync(directory);
  return assembleGraph(root, workspaceSources(root));
}

function assembleGraph(root: string, sources: Iterable<string>, singleEntry?: string) {
  const modules: SourceModule[] = [];
  const entries = new Set<string>();
  const loaded = new Set<string>();
  const visiting = new Set<string>();
  const moduleId = (path: string) => relative(root, path);

  function visit(file: string) {
    if (loaded.has(file)) return;
    if (visiting.has(file)) {
      throw new Error(`Cyclic Starstream import: ${[...visiting, file].map(moduleId).join(" → ")}`);
    }
    if (extname(file) !== ".star") {
      throw new Error(`Unsupported module artifact ${moduleId(file)}`);
    }

    visiting.add(file);
    const source = parseSource(file) as Ast;
    if (singleEntry === file || (singleEntry === undefined && [...declarations(source)].includes("Contract"))) {
      entries.add(moduleId(file));
    }
    const imports: [string, string][] = [];
    for (const path of importPaths(source)) {
      if (!path.startsWith("./") && !path.startsWith("../")) {
        throw new Error(`Import from ${moduleId(file)} requires a relative path: ${path}`);
      }
      const target = realpathSync(resolve(dirname(file), path));
      visit(target);
      imports.push([path, moduleId(target)]);
    }
    modules.push({ Module: { id: moduleId(file), source, imports: { $map: imports } } });
    visiting.delete(file);
    loaded.add(file);
  }

  for (const source of sources) visit(source);
  return { Modules: { modules, entries: [...entries] } };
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
