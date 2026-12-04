import { basename, join, resolve } from "node:path";
import { parseArgs } from "node:util";

const wasm = "starstream-to-wasm";
const runtime = "starstream-runtime";
const integrationPackages = new Map([
  ["bitwise", wasm],
  ["let_patterns", wasm],
  ["multifile", wasm],
  ["overflow", wasm],
  ["return_paths", wasm],
  ["snapshots", wasm],
  ["score", runtime],
  ["token_attach", runtime],
  ["token_mint_burn", runtime],
]);
const boundaryPackages = new Map([
  ["coordinator_calls", "starstream-proving-runtime"],
  ["effect_stack_walk", "starstream-proving-runtime"],
  ["effect_values", "starstream-proving-runtime"],
  ["ledger", "starstream-ledger"],
  ["proving", "starstream-ledger"],
]);
const integrationTargets = new Map([...integrationPackages, ...boundaryPackages]);
const outcomes = { ok: "passed", FAILED: "failed", ignored: "ignored" } as const;
type Outcome = (typeof outcomes)[keyof typeof outcomes];
type Suite = { id: string; source: string; cases: Map<string, Outcome>; ignoreReasons: Map<string, string> };

function suiteRows(log: string): Suite[] {
  const rows: Suite[] = [];
  let suite: Suite | undefined;
  let pendingTest: string | undefined;
  for (const line of log.split(/\r?\n/)) {
    const running = /^\s*Running (?:unittests )?(\S+) \((.+)\)$/.exec(line);
    if (running) {
      if (suite) throw new Error(`${suite.id} has no completed harness result`);
      const [, file, executable] = running;
      const target = file.startsWith("tests/") ? basename(file, ".rs") : "lib";
      const pkg = target === "lib"
        ? basename(executable).replace(/-[^-]+$/, "").replaceAll("_", "-")
        : integrationTargets.get(target);
      if (!pkg) throw new Error(`Unknown native test harness ${file}`);
      suite = { id: `${pkg}/${target}`, source: `${pkg}/${file}`, cases: new Map(), ignoreReasons: new Map() };
      continue;
    }
    if (!suite) continue;

    const test = /^test (.+) \.\.\. (ok|FAILED|ignored)(?:, (.*))?$/.exec(line);
    const continued = pendingTest && /^(ok|FAILED|ignored)(?:, (.*))?$/.exec(line);
    if (test || continued) {
      const [, name, verdict, reason] = test ?? [line, pendingTest!, continued![1], continued![2]];
      if (suite.cases.has(name)) throw new Error(`${suite.id} lists ${name} twice`);
      const outcome = outcomes[verdict as keyof typeof outcomes];
      suite.cases.set(name, outcome);
      if (outcome === "ignored" && reason) suite.ignoreReasons.set(name, reason);
      pendingTest = undefined;
      continue;
    }
    // Nested tool stderr can start on the libtest line before its verdict.
    const interrupted = /^test (.+) \.\.\.\s{2,}\S/.exec(line);
    if (interrupted) {
      if (pendingTest) throw new Error(`${suite.id} has no verdict for ${pendingTest}`);
      pendingTest = interrupted[1];
      continue;
    }

    const result = /^test result: \w+\. (\d+) passed; (\d+) failed; (\d+) ignored;/.exec(line);
    if (result) {
      if (pendingTest) throw new Error(`${suite.id} has no verdict for ${pendingTest}`);
      const cases = [...suite.cases.values()];
      const observed = Object.values(outcomes).map((outcome) => cases.filter((item) => item === outcome).length);
      const reported = result.slice(1).map(Number);
      if (observed.some((count, index) => count !== reported[index])) {
        throw new Error(`${suite.id} lists ${observed} cases, harness reported ${reported}`);
      }
      rows.push(suite);
      suite = undefined;
    }
  }
  if (suite) throw new Error(`${suite.id} has no completed harness result`);
  return rows;
}

function recordedRuntimeOutcome(result: string): string {
  if (!/^panic:/m.test(result)) return "returned";
  if (result.includes("effect not handled:")) return "unhandled-effect";
  if (result.includes("wasm trap:")) return "trap";
  return "panic-recorded";
}

function git(repository: string, ...arguments_: string[]): string {
  const result = Bun.spawnSync(["git", ...arguments_], { cwd: repository });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return result.stdout.toString();
}

function* wasmSnapshots(repository: string, revision: string, outcomes: Map<string, Outcome>) {
  const tests = `${wasm}/tests`;
  const snapshotDirectory = `${tests}/snapshots`;
  const tree = (path: string) => git(repository, "ls-tree", "-r", "-z", "--name-only", revision, "--", path)
    .split("\0").filter(Boolean).map(file => file.slice(path.length + 1));
  const snapshotFiles = tree(snapshotDirectory);
  const inputs = tree(`${tests}/inputs`).filter(name => name.endsWith(".star") && !name.includes("/"));
  const multifile = [...new Set(tree(`${tests}/multifile`).flatMap(name =>
    name.includes("/") ? [name.split("/")[0]] : [],
  ))];

  for (const [harness, entries] of [["inputs", inputs], ["multifile", multifile]] as const) {
    const prefix = `${harness}@`;
    const files = new Map(snapshotFiles.filter((file) => file.startsWith(prefix) && file.endsWith(".snap"))
      .map((file) => [file.slice(prefix.length, -".snap".length), file]));
    const different = new Set(entries).symmetricDifference(new Set(files.keys()));
    if (different.size) throw new Error(`${harness}: inputs and snapshots differ: ${[...different].sort().join(", ")}`);
    const outcome = outcomes.get(harness);
    if (outcome === undefined) throw new Error(`Missing Wasm snapshot harness result for ${harness}`);

    for (const name of entries.sort()) {
      const path = `${snapshotDirectory}/${files.get(name)!}`;
      const snapshot = git(repository, "show", `${revision}:${path}`).replaceAll("\r\n", "\n");
      const delimiter = "\n---\n";
      const header = snapshot.indexOf(delimiter);
      if (header === -1) throw new Error(`Missing snapshot header delimiter in ${path}`);
      const body = snapshot.slice(header + delimiter.length);
      const sections = new Set([...body.matchAll(/^==== (.+) ====$/gm)]
        .map((match) => match[1]).filter((section) => !section.startsWith("Test: ")));
      const parts = body.split(/^==== Test: (.+) ====$/m);
      const embedded = [];
      for (let i = 1; i < parts.length; i += 2) {
        embedded.push({ name: parts[i], outcome: recordedRuntimeOutcome(parts[i + 1]) });
      }
      yield {
        id: `${wasm}/tests/${harness}/${name}`,
        snapshot: path,
        status: outcome === "passed" ? "matched" : "unverified",
        sections: [...sections].sort(),
        embedded,
      };
    }
  }
}

const usage = "Usage: bun native-census.ts <static-log> <runtime-log> [--boundary-log <path>] [--revision <commit-id>]";
const { positionals, values } = parseArgs({
  options: { "boundary-log": { type: "string" }, revision: { type: "string" }, help: { type: "boolean", short: "h" } },
  allowPositionals: true,
});
if (values.help) {
  console.log(usage);
  process.exit(0);
}
if (positionals.length !== 2) {
  console.error(usage);
  process.exit(2);
}

const repository = resolve(import.meta.dir, "../..");
const { baseline } = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "docs/parity-inventory.toml")).text()) as {
  baseline: { starstream: string };
};
const revision = values.revision ?? baseline.starstream;
if (!/^[0-9a-f]{40}$/.test(revision)) throw new Error("Expected a full Starstream commit ID");
git(repository, "cat-file", "-e", `${revision}^{commit}`);
const logs = values["boundary-log"] ? [...positionals, values["boundary-log"]] : positionals;
const rows = (await Promise.all(logs.map(async (path) => suiteRows(await Bun.file(path).text())))).flat();
const suites = new Map(rows.map((row) => [row.id, row]));
const expected = new Set(["starstream-compiler/lib", "starstream-interpreter/lib", `${wasm}/lib`, `${runtime}/lib`]);
for (const [target, pkg] of values["boundary-log"] ? integrationTargets : integrationPackages) {
  if (target === "bitwise" && !git(repository, "ls-tree", revision, "--", `${pkg}/tests/${target}.rs`).trim()) continue;
  expected.add(`${pkg}/${target}`);
}
const different = expected.symmetricDifference(new Set(suites.keys()));
if (suites.size !== rows.length || different.size) {
  throw new Error(`Noncanonical harness set (${rows.length} entries, ${suites.size} distinct): ${[...different].sort().join(", ")}`);
}

const quote = JSON.stringify;
console.log("# Generated by native-census.ts using the runs in native-baseline.toml.");
console.log("# Harness pass/fail describes the assertion result, including tests of intentional rejections.");
console.log("# Embedded outcomes describe what the snapshot records for each entry.");
console.log("schema = 1");
console.log(`starstream = ${quote(revision)}`);
for (const id of [...suites.keys()].sort()) {
  const { source, cases, ignoreReasons } = suites.get(id)!;
  console.log(`\n[[suite]]\nid = ${quote(id)}\nsource = ${quote(source)}`);
  const names = [...cases.keys()].sort();
  for (const status of Object.values(outcomes)) {
    console.log(`${status} = [`);
    for (const name of names) {
      if (cases.get(name) === status) console.log(`  ${quote(name)},`);
    }
    console.log("]");
  }
  if (ignoreReasons.size) {
    console.log("ignore_reasons = [");
    for (const name of [...ignoreReasons.keys()].sort()) {
      console.log(`  { name = ${quote(name)}, reason = ${quote(ignoreReasons.get(name))} },`);
    }
    console.log("]");
  }
}
for (const program of wasmSnapshots(repository, revision, suites.get(`${wasm}/snapshots`)!.cases)) {
  console.log(`\n[[wasm_snapshot]]\nid = ${quote(program.id)}\nsnapshot = ${quote(program.snapshot)}`);
  console.log(`snapshot_status = ${quote(program.status)}\nsections = ${quote(program.sections)}`);
  console.log("embedded = [");
  for (const { name, outcome } of program.embedded) {
    console.log(`  { name = ${quote(name)}, recorded_outcome = ${quote(outcome)} },`);
  }
  console.log("]");
}
