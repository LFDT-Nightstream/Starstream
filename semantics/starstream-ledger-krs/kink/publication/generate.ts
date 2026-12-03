import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { blockInputs } from "../block-actions";
import { componentMethods } from "../rpc-interface/component-methods";
import { fixtureAccountInputs, initialBalance, publishCase, published, rpcFixture, type Observation } from "./observe-native";

const workspace = resolve(import.meta.dir, "../..");
const cases = join(import.meta.dir, "cases");
const generated = join(import.meta.dir, "generated");
const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const known = Bun.env.STARSTREAM_LEDGER_RPC_FIXTURES ?? join(workspace, "kink/rpc-interface");
const repository = Bun.env.STARSTREAM_SOURCE_REPOSITORY ?? resolve(workspace, "../..");
const original = Bun.spawnSync(["git", "show", `${revision}:starstream-ledger/tests/ledger.rs`], { cwd: repository });
strictEqual(original.exitCode, 0, original.stderr.toString());
const tests = original.stdout.toString();
const cycle = /async fn publish_package_cycle\(\) \{\s*let wasm = wat::parse_str\(\s*r#"([\s\S]*?)"#,/.exec(tests)?.[1];
ok(cycle);
strictEqual(await Bun.file(join(cases, "publish_package_cycle.wat")).text(), cycle);
const sha256 = (bytes: string | Uint8Array) => new Bun.CryptoHasher("sha256").update(bytes).digest("hex");

async function component(selector: "rpc_get_utxo_wit" | "publish_unsupported_utxo_method") {
  const marker = `async fn ${selector}() {`;
  const body = tests.slice(tests.indexOf(marker), tests.indexOf("#[tokio::test]", tests.indexOf(marker) + marker.length));
  const source = /common::runtime::compile_contract\(\s*r#"([\s\S]*?)"#,/.exec(body)?.[1];
  ok(source, selector);
  const prior = await Bun.file(join(known, `generated/${selector}.native.json`)).json();
  const bytes = Buffer.from(await Bun.file(join(known, `generated/${selector}.component.wasm`)).arrayBuffer());
  strictEqual(prior.target, revision);
  strictEqual(prior.selector, selector);
  strictEqual(prior.source_sha256, sha256(source));
  strictEqual(prior.component_sha256, sha256(bytes));
  const instances = await Bun.file(join(known, `cases/${selector}.json`)).json();
  deepStrictEqual(componentMethods(bytes), instances);
  const assertedWit = /str::from_utf8\(&wit\).unwrap\(\),\s*r#"([\s\S]*?)"#/.exec(body)?.[1];
  return { prior, bytes, instances, assertedWit };
}

function derive(instances: unknown) {
  const command = [Bun.env.KRS ?? "krs", "run", "--package", "starstream-ledger-krs", "--definition", "rpc-interface", "--output", "end",
    "--input", 'PGM="Interfaces"', "--input", `INSTANCES=${JSON.stringify(instances)}`];
  const run = Bun.spawnSync(command, { cwd: workspace, stdout: "pipe", stderr: "pipe" });
  strictEqual(run.exitCode, 0, run.stderr.toString());
  const end = JSON.parse(run.stdout.toString());
  deepStrictEqual(end.cells.k, { $seq: [] });
  ok(end.cells.rpc);
  return end.cells.rpc;
}

const [negative, withRpc] = await Promise.all([component("publish_unsupported_utxo_method"), component("rpc_get_utxo_wit")]);
const positive = published("--wat", Buffer.from(cycle));
strictEqual(positive.status, 201);
deepStrictEqual(positive.exports, []);
const rejected = published("--component", negative.bytes);
strictEqual(rejected.status, 400);
strictEqual(rejected.body, `failed to build contract WIT: ${negative.prior.native_error}`);
strictEqual(withRpc.prior.component_sha256, rpcFixture.digest);
strictEqual(withRpc.prior.instance, rpcFixture.instance);
const rpc = publishCase({
  component: withRpc.bytes.toString("hex"), balance: initialBalance, nonce: 2, rpc_instance: rpcFixture.instance,
});
ok(withRpc.assertedWit && rpc.rpc);
strictEqual(rpc.status, 201);
strictEqual(rpc.rpc.wit, withRpc.assertedWit);
strictEqual(rpc.rpc.wit, withRpc.prior.wit);
strictEqual(rpc.rpc.encoded_wit.length / 2, withRpc.prior.encoded_length);
await Bun.write(join(cases, "rpc_get_utxo_wit.wit.json"), JSON.stringify(withRpc.assertedWit) + "\n");

const emptyPolicy = derive([]);
const policyOrigin = "starstream-ledger/tests/ledger.rs";
type Publication = {
  id: string; selector: string; native: Observation; rpc: unknown; nonce?: number; seed?: boolean;
};
const publications: Publication[] = [
  { id: "publish_package_cycle", selector: "publish_package_cycle", native: positive, rpc: emptyPolicy },
  { id: "publish_unsupported_utxo_method", selector: "publish_unsupported_utxo_method", native: rejected, rpc: derive(negative.instances) },
  { id: "rpc_get_utxo_wit", selector: "rpc_get_utxo_wit", native: rpc, rpc: derive(withRpc.instances) },
];
const fee = publishCase({ component: positive.component, balance: 1, nonce: 2 });
const stale = publishCase({ component: positive.component, balance: 1, nonce: 0 });
const duplicate = publishCase({ component: positive.component, balance: initialBalance, nonce: 2, prepublish_nonce: 2 });
strictEqual(fee.status, 402);
strictEqual(fee.after.nonce, 2);
strictEqual(stale.status, 409);
strictEqual(stale.after.nonce, 0);
strictEqual(duplicate.body, `contract \`${positive.encoded_digest}\` already exists`);
publications.push(
  { id: "fee-after-nonce", selector: "publish_package_cycle", native: fee, rpc: emptyPolicy },
  { id: "nonce-before-fee", selector: "publish_package_cycle", native: stale, rpc: emptyPolicy, nonce: 0 },
  { id: "duplicate-before-nonce", selector: "publish_package_cycle", native: duplicate, rpc: emptyPolicy, seed: true },
);

await mkdir(generated, { recursive: true });
for (const { id, selector, native, rpc, nonce = 2, seed } of publications) {
  const digest = { $hex: native.digest };
  const component = { $hex: native.component };
  const request = { Publish: { digest, component, rpc, nonce, fee: native.envelope_bytes } };
  await Bun.write(join(cases, `${id}.json`), JSON.stringify(request, null, 2) + "\n");
  if (seed) {
    const contracts = { $map: [[digest, { Contract: { component, interfaces: [] } }]] };
    await Bun.write(join(cases, `${id}.contracts.json`), JSON.stringify(contracts, null, 2) + "\n");
  }
  const reason = id === selector
    ? `Pinned component publication and observed post-state at ${revision}`
    : `Authored signed-envelope and account control using the exact pinned component for ${selector}`;
  await Bun.write(join(cases, `${id}.toml`), `[inputs]
PGM = { "$data-file" = "${id}.json" }${seed ? `\nCONTRACTS = { "$data-file" = "${id}.contracts.json" }` : ""}
${fixtureAccountInputs(native.before)}
${blockInputs(native.before_blocks, native.before.height)}

[provenance]
found_by = "${policyOrigin}::${selector}"
reason = "${reason}"
`);
  await Bun.write(join(generated, `${id}.native.json`), JSON.stringify({ id, selector, revision, ...native }, null, 2) + "\n");
}
