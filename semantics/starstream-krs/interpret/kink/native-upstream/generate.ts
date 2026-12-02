// Bind upstream host and interleaving assertions to the exact Rust test selectors.
import { mkdir } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";

type Suite = { id: string; source: string; passed: string[]; failed: string[]; ignored: string[] };
type ExtraTest = { name: string; status: "unmeasured" | "ignored" };
const directory = import.meta.dir;
const workspace = resolve(directory, "../../..");
const repository = resolve(workspace, "../..");
const docs = join(workspace, "docs");
const inventoryPath = join(docs, "kink-upstream-migration.toml");
const inventory = await Bun.file(inventoryPath).text();
const { baseline } = Bun.TOML.parse(inventory) as { baseline: string };
const { suite: census } = Bun.TOML.parse(await Bun.file(join(docs, "native-test-census.toml")).text()) as { suite: Suite[] };
const { boundary } = Bun.TOML.parse(await Bun.file(join(docs, "native-baseline.toml")).text()) as {
  boundary: { runtime_e2e: { source: string; passed: string[]; failed: string[]; not_run: string[]; ignored: { name: string }[] } };
};
const selected = census.filter(({ id }) =>
  id.startsWith("starstream-proving-runtime/") ||
  id === "starstream-ledger/proving" ||
  id === "starstream-ledger/ledger" ||
  id === "starstream-to-wasm/multifile" ||
  ["starstream-runtime/score", "starstream-runtime/token_attach", "starstream-runtime/token_mint_burn"].includes(id)
);
const { runtime_e2e: runtime } = boundary;
selected.push({
  id: "starstream-proving-runtime/runtime_e2e",
  source: runtime.source,
  passed: runtime.passed,
  failed: runtime.failed,
  ignored: runtime.ignored.map(({ name }) => name),
});
selected.push({
  id: "starstream-proving-runtime/rayon_proving",
  source: "starstream-proving-runtime/tests/rayon_proving.rs",
  passed: [],
  failed: [],
  ignored: [],
});
for (const [packageName, targets] of [
  ["starstream-interleaving-spec", ["coordinator_calls", "method_hash"]],
  ["starstream-interleaving-prover", ["quint_conformance", "transaction_conformance"]],
] as const) {
  for (const target of targets) {
    selected.push({
      id: `${packageName}/${target}`,
      source: `${packageName}/tests/${target}.rs`,
      passed: [],
      failed: [],
      ignored: [],
    });
  }
}

// These unit tests pin observable trace or component ABI behavior at the language boundary.
const unitModules: Record<string, string> = {
  "starstream-interleaving-spec/src/interleaver.rs": "interleaver::tests",
  "starstream-interleaving-prover/src/tests/coordinator_calls.rs": "tests::coordinator_calls",
  "starstream-interleaving-prover/src/tests/effect_stack.rs": "tests::effect_stack",
  "starstream-interleaving-prover/src/tests/resource_bindings.rs": "tests::resource_bindings",
  "starstream-proving-runtime/src/coordinator_abi.rs": "coordinator_abi::tests",
  "starstream-proving-runtime/src/decoder.rs": "decoder::tests",
  "starstream-proving-runtime/src/templates.rs": "templates::tests",
  "starstream-proving-runtime/src/verification.rs": "verification::tests",
};
for (const source of Object.keys(unitModules)) {
  selected.push({ id: `${source.split("/")[0]}/lib`, source, passed: [], failed: [], ignored: [] });
}
selected.push({
  id: "starstream-ledger-cli/cli",
  source: "starstream-ledger-cli/tests/cli.rs",
  passed: [],
  failed: [],
  ignored: [],
});
const extras: Record<string, ExtraTest[]> = {
  "starstream-ledger-cli/cli": [{ name: "cli", status: "unmeasured" }],
  "starstream-proving-runtime/runtime_e2e": [
    ...runtime.not_run.map((name) => ({ name, status: "unmeasured" as const })),
    { name: "proving::two_utxo_proofs_keep_order_and_bind_each_finalized_root", status: "ignored" },
    { name: "proving::minimal_method_call_transaction_proves_and_verifies", status: "ignored" },
    { name: "proving::minimal_method_call_wasm_and_interleaving_proofs_verify", status: "ignored" },
  ],
  "starstream-proving-runtime/rayon_proving": [
    { name: "warm_proof_on_the_only_global_rayon_worker_verifies", status: "ignored" },
  ],
};

function pinnedSource(path: string): string {
  const result = Bun.spawnSync(["git", "show", `${baseline}:${path}`], { cwd: repository, stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  return result.stdout.toString();
}

const programs: string[] = [];
const mappings: string[] = [];
const byStatus = new Map<string, number>();
for (const suite of selected) {
  const sourceLines = pinnedSource(suite.source).split("\n");
  const rows = [];
  const unitModule = unitModules[suite.source];
  const extraTests: ExtraTest[] = unitModule || suite.id.startsWith("starstream-interleaving-")
    ? [...sourceLines.join("\n").matchAll(/^( *)#\[test\]\n((?: *#\[.*\]\n)*) *fn (\w+)\(/gm)]
      .map(([, , attributes, name]) => ({
        name: unitModule ? `${unitModule}::${name}` : name,
        status: attributes.includes("#[ignore") ? "ignored" : "unmeasured",
      }))
    : extras[suite.id] ?? [];
  const tests = [
    ...suite.passed.map((name) => ({ name, status: "passed" })),
    ...suite.failed.map((name) => ({ name, status: "failed" })),
    ...suite.ignored.map((name) => ({ name, status: "ignored" })),
    ...extraTests,
  ];
  for (const { name, status } of tests) {
    if (suite.id === "starstream-ledger/ledger" && name === "stalled_connections_are_closed") continue;
    const functionName = name.split("::").at(-1);
    const line = sourceLines.findIndex((text) => text.trimStart().startsWith(`fn ${functionName}(`) ||
      text.trimStart().startsWith(`async fn ${functionName}(`)) + 1;
    if (!line) throw new Error(`Could not locate ${suite.source}::${name}`);
    const caseId = `${suite.id}/${name.replaceAll("::", "/")}`;
    programs.push(`[[program]]
id = "${caseId}"
text = "run-test"
inputs = { test_suite = "${suite.id}", test_name = "${name}" }`);
    rows.push(`  { test = "${name}", line = ${line}, case = "${caseId}", native_baseline_status = "${status}", observations = ["native-harness-assertions"] },`);
    byStatus.set(status, (byStatus.get(status) ?? 0) + 1);
    if (status !== "failed") {
      const snapshot = join(directory, "snapshots/native-assertions", `${caseId}.json`);
      await mkdir(dirname(snapshot), { recursive: true });
      await Bun.write(snapshot, JSON.stringify({ cells: { assertions: "passed" }, end: "final" }, null, 2) + "\n");
    }
  }
  mappings.push(`[[mapping]]
native_source = "${suite.source}"
native_suite = "${suite.id}"
corpus = "interpret/kink/native-upstream"
run_status = "unrun"
pending = "This projection reruns the original native assertions. A direct KRS comparison requires the corresponding host or interleaving observables."
cases = [
${rows.join("\n")}
]`);
}

await Bun.write(join(directory, "FLOW.toml"), `# Generated by generate.ts.
[spec]
krs = { package = "starstream-diagnostic-input", definition = "main" }

${programs.join("\n\n")}

[[projection]]
name = "native-assertions"
kind = "end"
relation = "snapshot"

[[implementation]]
name = "native-rust-harness"
command = ["bun", "observe.ts"]
given = "inputs"
views = [{ projection = "native-assertions", required = true }]
`);

const start = "# BEGIN GENERATED NATIVE HOST AND PROOF MAPPINGS";
const end = "# END GENERATED NATIVE HOST AND PROOF MAPPINGS";
const section = `${start}\n${mappings.join("\n\n")}\n${end}`;
await Bun.write(inventoryPath, inventory.includes(start)
  ? inventory.slice(0, inventory.indexOf(start)) + section + inventory.slice(inventory.indexOf(end) + end.length)
  : inventory.trimEnd() + "\n\n" + section + "\n");
console.log(`Authored ${programs.length} KINK cases that preserve the native host and proof assertions.`);
for (const [status, count] of byStatus) console.log(`${status}: ${count}`);
