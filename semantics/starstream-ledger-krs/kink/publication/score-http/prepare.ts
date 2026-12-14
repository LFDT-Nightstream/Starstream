import { deepStrictEqual, strictEqual } from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { blockInputs } from "../../block-actions";
import { componentMethods } from "../../rpc-interface/component-methods";
import { fixtureAccountInputs } from "../observe-native";
import { componentSha256, observe, sourceSha256, target } from "./observe";

const here = import.meta.dir;
const workspace = resolve(here, "../../..");
const repository = Bun.env.STARSTREAM_SOURCE_REPOSITORY ?? resolve(workspace, "../..");
const work = join(here, "generated");
await mkdir(work, { recursive: true });
const exact = Bun.spawnSync(["git", "show", `${target}:examples/score.star`], { cwd: repository, stderr: "pipe" });
strictEqual(exact.exitCode, 0, exact.stderr.toString());
const sha256 = (bytes: Uint8Array) => new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
strictEqual(sha256(exact.stdout), sourceSha256);
const source = join(work, "score.star");
await Bun.write(source, exact.stdout);
const oracle = Bun.env.STARSTREAM_PINNED_COMPONENT_ORACLE ?? join(workspace, "kink/rpc-interface/generated/pinned-compile");
const component = Bun.spawnSync([oracle, source], { stderr: "pipe" });
strictEqual(component.exitCode, 0, component.stderr.toString());
strictEqual(sha256(component.stdout), componentSha256);
const inventory = componentMethods(component.stdout);
const derived = Bun.spawnSync([Bun.env.KRS ?? "krs", "run", "--package", "starstream-ledger-krs", "--definition",
  "rpc-interface", "--output", "end", "--input", 'PGM="Interfaces"', "--input", `INSTANCES=${JSON.stringify(inventory)}`], {
  cwd: workspace, stderr: "pipe",
});
strictEqual(derived.exitCode, 0, derived.stderr.toString());
const { cells } = JSON.parse(derived.stdout.toString());
deepStrictEqual(cells.k, { $seq: [] });
strictEqual(cells.rpc.Derived.instances.length, 1);
const native = observe(Buffer.from(component.stdout));
await Bun.write(join(work, "original.native.json"), JSON.stringify({ target, sourceSha256, componentSha256, ...native }, null, 2) + "\n");
const cases = join(here, "cases");
const names = ["fee-refusal", "same-nonce-retry", "exact-fee-publish"];
const lines = [416, 426, 459];
const inputs = new Map<number, string>();
for (const [index, frame] of native.publication.entries()) {
  const { requested, fee, before, digest } = frame;
  const term = JSON.stringify({ Publish: {
    digest: { $hex: digest }, component: { $hex: Buffer.from(component.stdout).toString("hex") },
    rpc: cells.rpc, nonce: requested, fee,
  } }, null, 2) + "\n";
  const prior = inputs.get(requested);
  if (prior !== undefined) {
    strictEqual(term, prior);
  } else {
    inputs.set(requested, term);
    await Bun.write(join(cases, `score-nonce-${requested}.json`), term);
  }
  await Bun.write(join(cases, `${names[index]}.toml`), `[inputs]
PGM = { "$data-file" = "score-nonce-${requested}.json" }
${fixtureAccountInputs(before)}
${blockInputs(frame.before_blocks, before.height)}

[provenance]
found_by = "starstream-ledger/tests/ledger.rs::http:${lines[index]}"
reason = "Observed original Score publication transition with the native ledger built from the checkout"
`);
}

await Bun.write(join(cases, "unfunded-score.toml"), `[inputs]
PGM = { "$data-file" = "score-nonce-1.json" }
${fixtureAccountInputs(native.initial_account.account)}
${blockInputs(native.initial_account.blocks, native.initial_account.height)}

[provenance]
found_by = "starstream-ledger/tests/ledger.rs::http:311–340"
reason = "Original signed Score publication by an absent account, observed with the native ledger built from the checkout"
`);
