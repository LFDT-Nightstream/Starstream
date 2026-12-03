// Preserve native module-graph workspaces and assert graphs over canonical paths.
import { mkdir } from "node:fs/promises";
import { dirname, join, relative, resolve } from "node:path";

const directory = import.meta.dir;
const workspace = resolve(directory, "../../..");
const repository = resolve(workspace, "../..");
const mapPath = join(workspace, "docs/kink-upstream-migration.toml");
const existing = await Bun.file(mapPath).text();
const { baseline } = Bun.TOML.parse(existing) as { baseline: string };
const native = "starstream-compiler/src/module_graph.rs";
const result = Bun.spawnSync(["git", "show", `${baseline}:${native}`], { cwd: repository, stderr: "pipe" });
if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
const source = result.stdout.toString();

function module(declares_contract: boolean, ...imports: string[]) {
  return { declares_contract, imports };
}

function resolved(modules: Record<string, ReturnType<typeof module>>, entries: string[], reachable_from_entry: string[]) {
  return { outcome: "resolved", modules, entries, reachable_from_entry };
}

const tests = {
  single_file_simple_chain: {
    entry: "entry.star",
    scan: false,
    cells: resolved({
      "entry.star": module(true, "helpers/math.star"),
      "helpers/math.star": module(false),
    }, ["entry.star"], ["entry.star", "helpers/math.star"]),
  },
  workspace_deduped_shared_helper: {
    entry: "a.star",
    scan: true,
    cells: resolved({
      "a.star": module(true, "helper.star"),
      "b.star": module(true, "helper.star"),
      "helper.star": module(false),
    }, ["a.star", "b.star"], ["a.star", "helper.star"]),
  },
  workspace_orphan_helper_loose_node: {
    entry: "main.star",
    scan: true,
    cells: resolved({
      "main.star": module(true),
      "orphan.star": module(false),
    }, ["main.star"], ["main.star"]),
  },
  workspace_cycle_detected: {
    entry: "main.star",
    scan: true,
    cells: {
      outcome: "rejected",
      diagnostics: [{ kind: "cycle", chain: ["a.star", "b.star", "a.star"] }],
    },
  },
  reachable_from_walks_subgraph: {
    entry: "a.star",
    scan: true,
    cells: resolved({
      "a.star": module(true, "shared.star"),
      "b.star": module(true),
      "shared.star": module(false),
    }, ["a.star", "b.star"], ["a.star", "shared.star"]),
  },
  workspace_in_memory: {
    entry: "main.star",
    scan: true,
    cells: resolved({
      "lib/math.star": module(false),
      "main.star": module(true, "lib/math.star"),
    }, ["main.star"], ["lib/math.star", "main.star"]),
  },
  import_errors_point_at_the_import: {
    entry: "main.star",
    scan: false,
    cells: {
      outcome: "rejected",
      diagnostics: [
        { kind: "read", path: "missing.star", importer: 0 },
        { kind: "non-relative", path: "lib.star", importer: 0 },
      ],
    },
  },
};

const testBodies = new Map([...source.matchAll(/^    fn (\w+)\(\) \{\n([\s\S]*?)^    \}/gm)]
  .map((match) => [match[1], { body: match[2], line: source.slice(0, match.index).split("\n").length }]));
const calls = /(?:write_file\(\s*&dir,\s*"([^"]+)",\s*"((?:[^"\\]|\\.)*)"\s*,?\s*\)|memory\.insert\(\s*"\/ws\/([^"]+)",\s*&b"((?:[^"\\]|\\.)*)"\[\.\.\]\s*,?\s*\))/g;
const programs: string[] = [];
const rows: string[] = [];
for (const [name, { entry, scan, cells }] of Object.entries(tests)) {
  const test = testBodies.get(name);
  if (!test) throw new Error(`Could not locate pinned test ${name}`);
  const files = [...test.body.matchAll(calls)].map(([, diskPath, diskText, memPath, memText]) =>
    [diskPath ?? memPath, JSON.parse(`"${diskText ?? memText}"`) as string] as const);
  if (files.length !== (test.body.match(/write_file\(|memory\.insert\(/g) ?? []).length ||
      !files.some(([file]) => file === entry)) {
    throw new Error(`Could not recover all files for ${name}`);
  }
  const root = join(directory, "fixtures", name);
  for (const [file, text] of files) {
    const path = join(root, file);
    await mkdir(dirname(path), { recursive: true });
    await Bun.write(path, text);
  }
  const fileInput = (file: string) => `{ "$file" = ${JSON.stringify(relative(repository, join(root, file)))} }`;
  const dependencies = files.map(([file]) => file).filter((file) => file !== entry);
  const program = `module_graph::tests::${name}`;
  programs.push(`[[program]]
id = "${name}"
text = "resolve-modules"
inputs = { source = ${fileInput(entry)}, entry_path = "${entry}", workspace = ${scan}, fixture_paths = ${JSON.stringify(dependencies)}, fixture_sources = [${dependencies.map(fileInput).join(", ")}] }`);
  rows.push(`  { test = "${name}", line = ${test.line}, case = "${name}", selector = "${program}", expected = "${cells.outcome}", observations = ["native-module-graph"] },`);
  const snapshot = join(directory, "snapshots/module-graph", `${name}.json`);
  await mkdir(dirname(snapshot), { recursive: true });
  await Bun.write(snapshot, JSON.stringify({ cells, end: "final" }, null, 2) + "\n");
}
await Bun.write(join(directory, "FLOW.toml"), `# Generated by generate.ts.
[spec]
krs = { package = "starstream-diagnostic-input", definition = "main" }

[corpus]
root = "../../../../.."

${programs.join("\n\n")}

[[projection]]
name = "module-graph"
kind = "end"
relation = "snapshot"

[[implementation]]
name = "native-module-loader"
command = ["../../../target/debug/starstream-native-oracle", "--module-graph"]
given = "inputs"
views = [{ projection = "module-graph", required = true }]
`);

const direct = join(directory, "direct");
await mkdir(direct, { recursive: true });
await Bun.write(join(direct, "FLOW.toml"), `# Generated by ../generate.ts.
[spec]
krs = { package = "starstream-diagnostic-input", definition = "source-graph" }

[corpus]
root = "../../../../../.."

${programs.join("\n\n")}

[[projection]]
name = "source-graph"
kind = "end"
compare = ["outcome", "modules", "entries", "reachable_from_entry", "diagnostics"]

[[implementation]]
name = "krs-source-loader"
command = ["bun", "../../observe-source-graph.ts", "--krs"]
given = "inputs"
time_ms = 120000
omits = ["k", "operation", "source", "entry_path", "fixture_paths", "fixture_sources", "workspace"]
views = [{ projection = "source-graph", required = false }]

[[implementation]]
name = "native-source-loader"
command = ["bun", "../../observe-source-graph.ts", "--native"]
given = "inputs"
omits = ["k", "operation", "source", "entry_path", "fixture_paths", "fixture_sources", "workspace"]
views = [{ projection = "source-graph", required = false }]

[[check]]
name = "module-loader-parity"
projection = "source-graph"
subjects = ["krs-source-loader", "native-source-loader"]
`);

const start = "# BEGIN GENERATED MODULE LOADER MAPPINGS";
const end = "# END GENERATED MODULE LOADER MAPPINGS";
const section = `${start}
[[mapping]]
native_source = "${native}"
native_module = "module_graph::tests"
corpus = "syntax/kink/module-graph-upstream"
run_status = "unrun"
fixture_adaptation = "Original relative file layouts and contents are preserved. All cases use MemoryFs and compare fixture-relative module paths, including tests whose Rust harness uses a temporary directory."
pending = "The native snapshot fixes the resolved graph or attributed resolution errors. The direct/ flow compares the two loaders on the same files."
cases = [
${rows.join("\n")}
]
${end}`;
await Bun.write(mapPath, existing.includes(start)
  ? existing.slice(0, existing.indexOf(start)) + section + existing.slice(existing.indexOf(end) + end.length)
  : existing.trimEnd() + "\n\n" + section + "\n");
console.log(`Authored ${programs.length} module-graph cases and native expectations.`);
