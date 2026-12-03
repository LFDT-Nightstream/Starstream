import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { componentMethods } from "../../../../starstream-ledger-krs/kink/rpc-interface/component-methods";
import { packageDirectory, runDefinition } from "../../../krs-run";
import { pinnedRevision, repository, sourceFile } from "../score-runtime/fixture";

const executable = Bun.env.STARSTREAM_LEDGER_EXTERNAL_SCORE_ORACLE ??
  join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-pinned-ledger-external-score-oracle");
const pin = await pinnedRevision();
const original = Bun.spawnSync(["git", "show", `${pin}:${sourceFile}`], { cwd: repository });
assert.equal(original.exitCode, 0, original.stderr.toString());
const generated = join(import.meta.dir, "generated");
const ledger = join(packageDirectory, "../starstream-ledger-krs/Cargo.toml");

type Native = { lookup_digests: string[]; provider_digest: string; provider_bytes: number };
type Bytes = { $hex: string };

function providerRead(requested: string[], digest: string, bytes: number) {
  return { requested, digest, bytes };
}

async function observeLedgerRead() {
  const observed = await Bun.file(join(generated, "observed.json")).json() as Native;
  assert.equal(observed.lookup_digests.length, 1);
  const provider = await Bun.file(join(generated, "provider.wasm")).bytes();
  const providerDigest = new Bun.CryptoHasher("sha256").update(provider).digest("hex");
  assert.equal(providerDigest, observed.provider_digest);
  const policy = runDefinition("starstream-ledger-krs", "rpc-interface", "--manifest-path", ledger,
    "--input", 'PGM="Interfaces"', "--input", `INSTANCES=${JSON.stringify(componentMethods(provider))}`);
  assert.deepEqual(policy.cells.k, { $seq: [] });
  const rpc = policy.cells.rpc as { Derived?: { instances: unknown[] } };
  assert.ok(rpc.Derived);
  const contracts = { $map: [[{ $hex: providerDigest }, {
    Contract: { component: { $hex: provider.toHex() }, interfaces: rpc.Derived.instances },
  }]] };
  const [request] = observed.lookup_digests;
  const read = runDefinition("starstream-ledger-krs", "read", "--manifest-path", ledger,
    "--input", `PGM=${JSON.stringify({ GetContract: { digest: { $hex: request } } })}`,
    "--input", `CONTRACTS=${JSON.stringify(contracts)}`);
  assert.deepEqual(read.cells.k, { $seq: [] });
  const result = read.cells.result as { Component?: { component: Bytes } };
  assert.ok(result.Component);
  const returned = Buffer.from(result.Component.component.$hex, "hex");
  return providerRead([request], new Bun.CryptoHasher("sha256").update(returned).digest("hex"), returned.length);
}

if (Bun.argv.includes("--materialize")) {
  await mkdir(generated, { recursive: true });
  const observed = Bun.spawnSync([executable, generated], { stdin: original.stdout });
  assert.equal(observed.exitCode, 0, observed.stderr.toString());
  await Bun.write(join(generated, "observed.json"), observed.stdout);
} else {
  const { protocol, inputs } = await Bun.stdin.json() as {
    protocol: string; inputs: { source: { $hex: string } };
  };
  assert.equal(protocol, "kink-implementation/6");
  const source = Buffer.from(inputs.source.$hex, "hex");
  assert.deepEqual(source, Buffer.from(original.stdout));
  let result: unknown;
  if (Bun.argv.includes("--krs-lookup")) {
    result = await observeLedgerRead();
  } else {
    const observed = Bun.spawnSync([executable], { stdin: source });
    assert.equal(observed.exitCode, 0, observed.stderr.toString());
    const native = JSON.parse(observed.stdout.toString()) as Native;
    result = Bun.argv.includes("--native-lookup")
      ? providerRead(native.lookup_digests, native.provider_digest, native.provider_bytes) : native;
  }
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(result) }, readings: [] }));
}
