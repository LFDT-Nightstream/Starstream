// Import native Wasm workspaces and seed core Wasm, component WIT, and execution expectations.
import { mkdir } from "node:fs/promises";
import { basename, join, resolve } from "node:path";

type NativeSnapshot = {
  id: string;
  snapshot: string;
  sections: string[];
  embedded: { name: string; recorded_outcome: string }[];
};

const directory = import.meta.dir;
const workspace = resolve(directory, "../../..");
const repository = resolve(workspace, "../..");
const inventoryPath = join(workspace, "docs/kink-upstream-migration.toml");
const inventory = await Bun.file(inventoryPath).text();
const { baseline } = Bun.TOML.parse(inventory) as { baseline: string };
const { wasm_snapshot: fixtures } = Bun.TOML.parse(
  await Bun.file(join(workspace, "docs/native-test-census.toml")).text(),
) as { wasm_snapshot: NativeSnapshot[] };
const typeCorpus = join(workspace, "typecheck/diagnostics-kink/wasm-upstream");
const syntaxCorpus = join(workspace, "syntax/kink/wasm-upstream");
const graphCorpus = join(workspace, "syntax/kink/wasm-workspace-upstream");
const runtimeCorpus = join(workspace, "interpret/kink/upstream");
const nativeSource = "starstream-to-wasm/tests/snapshots.rs";
const fixtureFiles = "starstream-to-wasm/tests";

function git(...args: string[]): string {
  const result = Bun.spawnSync(["git", ...args], { cwd: repository, stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  return result.stdout.toString();
}

function fileInput(path: string): string {
  return `{ "$file" = ${JSON.stringify(path)} }`;
}

async function writeSnapshot(corpus: string, projection: string, id: string, value: object) {
  const target = join(corpus, "snapshots", projection, `${id}.json`);
  await mkdir(resolve(target, ".."), { recursive: true });
  await Bun.write(target, JSON.stringify(value, null, 2) + "\n");
}

function diagnosticText(text: string, caseId: string): string {
  return text.replace(/\x1b\]8;;([^\x1b]+)\x1b\\(\w+) \(link\)\x1b\]8;;\x1b\\/g, "$2 ($1)")
    .replaceAll(`$PWD/tests/${caseId}/`, "/fixture/");
}

function workspaceGraph(body: string) {
  function ids(field: string) {
    const list = new RegExp(`^    ${field}: \\[([\\s\\S]*?)^    \\],`, "m").exec(body)?.[1];
    if (list === undefined) throw new Error(`Missing ${field} in workspace snapshot`);
    return [...list.matchAll(/ModuleId\((\d+)\)/g)].map(([, id]) => Number(id));
  }
  const edges = Object.fromEntries([...body.matchAll(/^        ModuleId\((\d+)\): \[([\s\S]*?)^        \],/gm)]
    .map(([, id, items]) => [id, [...items.matchAll(/def_index: (\d+),\s+target: ModuleId\((\d+)\),\s+span: (\d+)\.\.(\d+),/g)]
      .map(([, definition, target, start, end]) => ({
        definition: Number(definition), target: Number(target), span: [Number(start), Number(end)],
      }))]));
  const count = /^    modules\.len\(\): (\d+),$/m.exec(body)?.[1];
  if (!count || !body.includes("edges:")) throw new Error("Missing workspace graph fields");
  return { module_count: Number(count), topological_order: ids("topo_order"), contract_entries: ids("contract_entries"), edges };
}

function observedTest(body: string, outcome: string) {
  if (outcome === "returned") {
    const result = /^events: ([\s\S]*)\noutputs: ([\s\S]*)$/.exec(body);
    if (!result) throw new Error("Successful embedded test must record events and outputs");
    return { outcome, events: result[1], outputs: result[2] };
  }
  const failure = /^(?: +\d+: )?(effect not handled: .*|wasm trap: .*)$/m.exec(body)?.[1];
  if (!failure) throw new Error("Missing embedded test failure reason");
  return { outcome, error: failure.replace(/^wasm trap: /, "") };
}

const emissions: string[] = [];
const astPrograms: { id: string; file: string }[] = [];
const graphPrograms: string[] = [];
const diagnostics: string[] = [];
const typePrograms: string[] = [];
const runtime: string[] = [];
const nativeWit: string[] = [];
const nativeWat: string[] = [];
const rows: string[] = [];
for (const fixture of fixtures) {
  const { id, snapshot, sections, embedded } = fixture;
  const caseId = id.slice(fixtureFiles.length + 1);
  const workspaceFixture = !id.endsWith(".star");
  const text = git("show", `${baseline}:${snapshot}`);
  const headings = [...text.matchAll(/^==== (.+) ====$/gm)];
  const blocks = new Map(headings.map((heading, index) => [
    heading[1], text.slice(heading.index + heading[0].length, headings[index + 1]?.index).trim(),
  ]));
  const phase = sections.includes("Type error") ? "type-rejected"
    : caseId === "multifile/helper_codegen_error" ? "codegen-rejected" : "emitted";
  const sourceFiles = workspaceFixture
    ? git("ls-tree", "-r", "--name-only", baseline, "--", id).trimEnd().split("\n").filter((path) => path.endsWith(".star"))
    : [id];
  const mainFile = workspaceFixture
    ? sourceFiles.find((path) => basename(path) === "main.star")
      ?? sourceFiles.find((path) => blocks.has(basename(path)))
    : id;
  if (!mainFile) throw new Error(`Could not identify the primary source of ${id}`);
  const needsWasm = caseId === "inputs/require_hash_preimage.star";
  const paths = workspaceFixture ? sourceFiles.map((path) => path.slice(id.length + 1))
    : [needsWasm ? caseId : basename(id)];
  const entry = paths[sourceFiles.indexOf(mainFile)];
  const dependencies = sourceFiles.filter((path) => path !== mainFile);
  const dependencyPaths = paths.filter((path) => path !== entry);
  const corpus = phase === "type-rejected" ? "typecheck/diagnostics-kink/wasm-upstream" : "emit-wasm/kink/upstream";
  const observed = phase === "emitted" ? ["native-component-wit"] : [];
  const wat = blocks.get("Core WebAssembly");
  if (wat) observed.push("native-core-wasm");
  const ast = blocks.get("AST");
  const inference = blocks.get("Inference trace");
  const typedAst = blocks.get("Typed AST");
  const graph = blocks.get("Workspace");
  const diagnosticBlock = phase === "type-rejected" ? blocks.get("Type error")
    : phase === "codegen-rejected" ? blocks.get(basename(entry)) : undefined;
  const codes = [...(diagnosticBlock ?? "").matchAll(/\b(E\d{4}) \(link\)/g)].map((match) => match[1]);
  const errors = [...(diagnosticBlock ?? "").matchAll(/^  x (.+)$/gm)].map((match) => match[1]);
  const fields = [`source = ${fileInput(mainFile)}`, `entry_path = ${JSON.stringify(entry)}`];
  if (workspaceFixture) fields.push("workspace = true");
  if (needsWasm) fields.push("needs_sha256lib = true");
  if (dependencies.length) {
    fields.push(`fixture_paths = ${JSON.stringify(dependencyPaths)}`);
    fields.push(`fixture_sources = [${dependencies.map(fileInput).join(", ")}]`);
  }
  const program = `[[program]]\nid = ${JSON.stringify(caseId)}\ntext = "compile"\ninputs = { ${fields.join(", ")} }`;
  if (graph !== undefined) {
    observed.push("native-workspace-graph");
    graphPrograms.push(program.replace('text = "compile"', 'text = "resolve-modules"'));
    await writeSnapshot(graphCorpus, "workspace-graph", caseId, { cells: workspaceGraph(graph), end: "final" });
  }
  if (ast !== undefined) {
    observed.push("native-ast-snapshot");
    astPrograms.push({ id: caseId, file: mainFile });
    await writeSnapshot(syntaxCorpus, "native-ast", caseId, { cells: { ast }, end: "final" });
  }
  if (inference !== undefined && typedAst !== undefined) {
    observed.push("native-inference", "native-typed-ast");
    typePrograms.push(program);
    await writeSnapshot(typeCorpus, "native-typecheck", caseId, {
      cells: { inference, typed_ast: typedAst }, end: "final",
    });
  }
  if (diagnosticBlock !== undefined) {
    observed.push("native-diagnostic-snapshot");
    const message = diagnosticText(diagnosticBlock, caseId);
    if (phase === "type-rejected") {
      diagnostics.push(program);
      await writeSnapshot(typeCorpus, "native-typecheck", caseId, {
        cells: { phase, rendered: message }, end: "final",
      });
    } else {
      await writeSnapshot(directory, "codegen-diagnostic", caseId, {
        answer: "rejected",
        message,
        refused: { end: "crate::compiler_diagnostic", reason: `codegen:dependency:${errors[0]}` },
      });
    }
  }
  const embeddedTests: string[] = [];
  for (const [index, { name, recorded_outcome }] of embedded.entries()) {
    const testId = `${caseId}/test-${index + 1}`;
    const body = blocks.get(`Test: ${name}`);
    if (!body) throw new Error(`Missing embedded test ${name} in ${snapshot}`);
    const target = join(runtimeCorpus, "snapshots/embedded-test", `${testId}.json`);
    const value = { cells: observedTest(body, recorded_outcome), end: "final" };
    await mkdir(resolve(target, ".."), { recursive: true });
    await Bun.write(target, JSON.stringify(value, null, 2) + "\n");
    embeddedTests.push(`{ name = ${JSON.stringify(name)}, expected = "${recorded_outcome}", case = "${testId}", corpus = "interpret/kink/upstream", observations = ["native-runtime-snapshot"] }`);
    runtime.push(`[[program]]\nid = "${testId}"\ntext = "run-test"\ninputs = { ${fields.join(", ")}, test_name = ${JSON.stringify(name)} }`);
  }
  const evidence = [
    `test = "${workspaceFixture ? "multifile" : "inputs"}"`, `input = ${JSON.stringify(id)}`,
    `case = ${JSON.stringify(caseId)}`, `corpus = ${JSON.stringify(corpus)}`, `snapshot = ${JSON.stringify(snapshot)}`,
    `expected = "${phase}"`, `observations = ${JSON.stringify(observed)}`,
    ...(graph === undefined ? [] : ['graph_corpus = "syntax/kink/wasm-workspace-upstream"']),
    ...(ast === undefined ? [] : ['ast_corpus = "syntax/kink/wasm-upstream"']),
    ...(typedAst === undefined ? [] : ['type_corpus = "typecheck/diagnostics-kink/wasm-upstream"']),
    ...(codes.length ? [`codes = ${JSON.stringify(codes)}`] : []),
    ...(errors.length ? [`errors = ${JSON.stringify(errors)}`] : []),
    ...(embeddedTests.length ? [`embedded = [${embeddedTests.join(", ")}]`] : []),
    ...(needsWasm ? ['requires = "prebuilt target/wasm32-unknown-unknown/release/sha256lib.wasm, overridable with STARSTREAM_UPSTREAM_SHA256LIB"'] : []),
  ];
  rows.push(`  { ${evidence.join(", ")} },`);
  if (phase !== "type-rejected") emissions.push(program);
  if (phase !== "emitted") continue;

  const wit = workspaceFixture
    ? Object.fromEntries(paths.flatMap((path) => {
      const block = blocks.get(basename(path));
      return block?.startsWith("package ") ? [[path, block]] : [];
    }))
    : { [entry]: blocks.get("WIT") };
  if (!Object.values(wit).length || Object.values(wit).some((block) => !block?.startsWith("package "))) {
    throw new Error(`Missing component WIT in ${snapshot}`);
  }
  nativeWit.push(caseId);
  const snapshots: { projection: string; cells: object }[] = [
    { projection: "component-wit", cells: { wit } },
  ];
  if (wat) {
    if (!wat.startsWith("(module")) throw new Error(`Expected core WebAssembly in ${snapshot}`);
    nativeWat.push(caseId);
    snapshots.push({ projection: "core-wasm", cells: { wat: { [entry]: wat } } });
  }
  for (const { projection, cells } of snapshots) {
    await writeSnapshot(directory, projection, caseId, { cells, end: "final" });
  }
}

const header = `# Generated by emit-wasm/kink/upstream/generate-snapshots.ts.
[spec]
krs = { package = "starstream-diagnostic-input", definition = "main" }

[corpus]
root = "../../../../.."
`;
await Bun.write(join(directory, "FLOW.toml"), `${header}
${emissions.join("\n\n")}

[[projection]]
name = "component-wit"
kind = "end"
relation = "snapshot"
domain = { include = [${nativeWit.map((id) => JSON.stringify(id)).join(", ")}] }

[[projection]]
name = "codegen-diagnostic"
kind = "accepts"
relation = "snapshot"
domain = { exclude = [${nativeWit.map((id) => JSON.stringify(id)).join(", ")}] }

[[projection]]
name = "core-wasm"
kind = "end"
relation = "snapshot"
domain = { include = [${nativeWat.map((id) => JSON.stringify(id)).join(", ")}] }

[[implementation]]
name = "starstream-native-wasm"
command = ["../../../target/debug/starstream-native-oracle", "--component-wit"]
given = "inputs"
views = [
  { projection = "component-wit", required = true },
  { projection = "codegen-diagnostic", required = true },
]

[[implementation]]
name = "starstream-native-core-wasm"
command = ["../../../target/debug/starstream-native-oracle", "--core-wasm"]
given = "inputs"
views = [{ projection = "core-wasm", required = true }]
`);
await mkdir(typeCorpus, { recursive: true });
await Bun.write(join(typeCorpus, "FLOW.toml"), `${header}
${[...diagnostics, ...typePrograms].join("\n\n")}

[[projection]]
name = "native-typecheck"
kind = "end"
relation = "snapshot"

[[implementation]]
name = "starstream-native-module-typechecker"
command = ["../../../target/debug/starstream-native-oracle", "--module-typecheck-snapshot"]
given = "inputs"
views = [{ projection = "native-typecheck", required = true }]
`);
const syntaxHeader = header.replace("starstream-diagnostic-input", "starstream-syntax");
await Bun.write(join(syntaxCorpus, "FLOW.toml"), `${syntaxHeader.replace('definition = "main"', 'definition = "snapshot-input"')}
${astPrograms.map(({ id, file }) => `[[program]]\nid = ${JSON.stringify(id)}\ntext = "read-source"\ninputs = { source = { "$file" = ${JSON.stringify(file)} } }`).join("\n\n")}

[[projection]]
name = "native-ast"
kind = "end"
relation = "snapshot"

[[implementation]]
name = "starstream-native-parser"
command = ["../../../target/debug/starstream-native-oracle", "--parse-program-snapshot"]
given = "inputs"
omits = ["k", "request", "source"]
views = [{ projection = "native-ast", required = true }]
`);
const syntaxAcceptance = join(syntaxCorpus, "acceptance");
await mkdir(syntaxAcceptance, { recursive: true });
await Bun.write(join(syntaxAcceptance, "FLOW.toml"), `${syntaxHeader.replace('definition = "main"', 'definition = "parse"').replace('root = "../../../../.."', 'root = "../../../../../.."')}
${astPrograms.map(({ id, file }) => `[[program]]\nid = ${JSON.stringify(id)}\nfile = ${JSON.stringify(file)}`).join("\n\n")}

[[projection]]
name = "acceptance"
kind = "accepts"

[[implementation]]
name = "starstream-native-parser"
command = ["../../../../target/debug/starstream-native-oracle", "--parse-acceptance"]
given = "inputs"
omits = ["k", "ast"]
views = [{ projection = "acceptance", required = true }]
`);
await Bun.write(join(graphCorpus, "FLOW.toml"), `${header}
${graphPrograms.join("\n\n")}

[[projection]]
name = "workspace-graph"
kind = "end"
relation = "snapshot"

[[implementation]]
name = "starstream-native-module-loader"
command = ["../../../target/debug/starstream-native-oracle", "--module-graph-snapshot"]
given = "inputs"
views = [{ projection = "workspace-graph", required = true }]
`);
await Bun.write(join(runtimeCorpus, "FLOW.toml"), `${header}
${runtime.join("\n\n")}

[[projection]]
name = "embedded-test"
kind = "end"
relation = "snapshot"

[[implementation]]
name = "starstream-native-embedded-tests"
command = ["../../../target/debug/starstream-native-oracle", "--embedded-test"]
given = "inputs"
views = [{ projection = "embedded-test", required = true }]
`);

const start = "# BEGIN GENERATED WASM SNAPSHOT MAPPINGS";
const end = "# END GENERATED WASM SNAPSHOT MAPPINGS";
const section = `${start}
[[mapping]]
native_source = "${nativeSource}"
run_status = "unrun"
pending = "Formatter equality is formatter-only. Native artifact, frontend, diagnostic, and embedded-test projections pin the corresponding upstream observations. Direct KRS comparisons require matching artifact and transaction views."
cases = [
${rows.join("\n")}
]
${end}`;
await Bun.write(inventoryPath, inventory.includes(start)
  ? inventory.slice(0, inventory.indexOf(start)) + section + inventory.slice(inventory.indexOf(end) + end.length)
  : inventory.trimEnd() + "\n\n" + section + "\n");
console.log(`Authored ${emissions.length} emission and ${diagnostics.length} static diagnostic cases with ${nativeWit.length} WIT and ${nativeWat.length} core Wasm expectations.`);
console.log(`Authored ${astPrograms.length} AST, ${graphPrograms.length} workspace graph, and ${typePrograms.length} typed AST and inference cases.`);
console.log(`Authored ${runtime.length} embedded test cases and ${fixtures.flatMap(({ embedded }) => embedded).length} pinned runtime expectations.`);
