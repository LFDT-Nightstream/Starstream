import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";

const workspace = resolve(import.meta.dir, "../../..");
const roadmap = Bun.TOML.parse(await Bun.file(join(workspace, "docs/semantics-roadmap.toml")).text()) as {
  completion_target: { starstream: string };
};
const nativeRevision = roadmap.completion_target.starstream;
const runtime = ["-p", "starstream-proving-runtime", "--features", "proof-tests"];
const cargoTest = ["cargo", "test", "--locked", "--release", "--color", "never"];
const groups = [
  {
    package: "starstream-proving-runtime",
    options: runtime,
    targets: [
      { name: "coordinator_calls", selectors: [
        "nested_and_repeated_calls_have_separate_traces_and_match_boundaries",
        "caller_effect_handler_can_invoke_another_script",
      ] },
      { name: "effect_stack_walk", selectors: [
        "nested_effect_reaches_the_enclosing_scope_past_the_raisers_own",
        "outer_handler_can_construct_a_utxo_that_raises_through_it",
      ] },
      { name: "effect_values", selectors: [
        "outer_handler_receives_arguments_and_returns_a_wide_scalar",
        "handler_results_preserve_scalar_widths_and_signed_bits",
      ] },
      { name: "runtime_e2e", selectors: [
        "minimal_method_call_transaction_satisfies_the_circuit",
        "score_transaction_satisfies_the_circuit",
        "storage_counter_transaction_satisfies_the_circuit",
        "multiple_utxos_finalize_in_allocation_order_with_consumed_gap",
      ] },
      { name: "runtime_e2e", selectors: [
        "traced_transactions_satisfy_the_quint_specification",
        "proving::minted_payment_proof_round_trip",
        "proving::two_utxo_proofs_keep_order_and_bind_each_finalized_root",
        "proving::minimal_method_call_transaction_proves_and_verifies",
        "proving::minimal_method_call_wasm_and_interleaving_proofs_verify",
      ], ignored: true },
      { name: "rayon_proving", selectors: ["warm_proof_on_the_only_global_rayon_worker_verifies"], ignored: true },
    ],
  },
  {
    package: "starstream-ledger",
    options: ["-p", "starstream-ledger"],
    targets: [
      { name: "proving", selectors: [
        "pay_to_public_key_spend_proves_the_stored_signer",
        "authorized_amount_transactions_prove_and_verify",
        "coordination_script_transactions_prove_and_verify",
      ], ignored: true },
    ],
  },
  {
    package: "starstream-interleaving-prover",
    options: ["-p", "starstream-interleaving-prover"],
    targets: [
      { name: "transaction_conformance", selectors: ["transaction_digest_rejects_wrong_instance_roots"] },
    ],
  },
];
const plan = groups.map((group) => ({
  package: group.package,
  build: [...cargoTest, ...group.options, ...[...new Set(group.targets.map(({ name }) => name))]
    .flatMap((name) => ["--test", name]), "--no-run"],
  tests: group.targets.flatMap(({ name, selectors, ignored }) => selectors.map((selector) => ({
    source: `${group.package}/tests/${name}.rs`,
    selector,
    command: [...cargoTest, ...group.options, "--test", name, "--", "--exact", selector, ...(ignored ? ["--ignored"] : [])],
  }))),
}));

const [mode, checkout, destination] = Bun.argv.slice(2);
if (mode === "--plan" && Bun.argv.length === 3) {
  console.log(JSON.stringify({ nativeRevision, plan }, null, 2));
} else if (mode === "--run" && checkout && destination && Bun.argv.length === 5) {
  if (Bun.env.CI !== "true") throw new Error("Run the release proof tests on CI");
  const cwd = resolve(checkout);
  const output = resolve(destination);

  function capture(command: string[]) {
    const result = Bun.spawnSync(command, { cwd });
    if (result.exitCode !== 0) throw new Error(`${command.join(" ")}: ${result.stderr.toString()}`);
    return result.stdout.toString().trim();
  }

  if (capture(["git", "rev-parse", "HEAD"]) !== nativeRevision) {
    throw new Error(`Release proofs require Starstream ${nativeRevision}`);
  }
  function verifyTrackedFiles() {
    if (capture(["git", "status", "--porcelain", "--untracked-files=no"])) {
      throw new Error("The native proof checkout has modified tracked files");
    }
  }
  verifyTrackedFiles();
  const lockSha256 = new Bun.CryptoHasher("sha256")
    .update(await Bun.file(join(cwd, "Cargo.lock")).arrayBuffer()).digest("hex");
  const toolchain = capture(["rustc", "--version", "--verbose"]);
  await mkdir(output, { recursive: true });
  const provenance = {
    nativeRevision, lockSha256, toolchain,
    repository: Bun.env.GITHUB_REPOSITORY, runId: Bun.env.GITHUB_RUN_ID, runAttempt: Bun.env.GITHUB_RUN_ATTEMPT,
    job: Bun.env.GITHUB_JOB,
  };

  async function run(stem: string, command: string[]) {
    const started = new Date().toISOString();
    const stdout = `${stem}.stdout`;
    const stderr = `${stem}.stderr`;
    const log = Bun.file(join(output, stdout));
    console.log(command.join(" "));
    const child = Bun.spawn(command, { cwd, stdout: log, stderr: Bun.file(join(output, stderr)) });
    const exit = await child.exited;
    const exactlyOnePassed = /^test result: ok\. 1 passed; 0 failed; 0 ignored;/m.test(await log.text());
    return { command, exit, exactlyOnePassed, stdout, stderr, started, finished: new Date().toISOString() };
  }

  let successful = true;
  for (const group of plan) {
    const build = await run(`${group.package}-build`, group.build);
    successful = build.exit === 0 && successful;
    await Bun.write(join(output, `${group.package}-build.json`), JSON.stringify({ ...provenance, ...build }, null, 2));
    if (build.exit !== 0) continue;
    for (const { source, selector, command } of group.tests) {
      const stem = selector.replaceAll("::", "-");
      const result = await run(stem, command);
      const passed = result.exit === 0 && result.exactlyOnePassed;
      successful = passed && successful;
      await Bun.write(join(output, `${stem}.json`), JSON.stringify({ ...provenance, source, selector, passed, ...result }, null, 2));
    }
  }
  verifyTrackedFiles();
  process.exitCode = successful ? 0 : 1;
} else {
  throw new Error("Usage: bun run-release.ts --plan | --run <pinned checkout> <receipt directory>");
}
