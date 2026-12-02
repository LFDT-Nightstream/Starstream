import assert from "node:assert/strict";
import { join } from "node:path";
import { accountsFromWire, submissionAccounts, type AccountWire } from "../../../../../starstream-ledger-krs/kink/funding/account-inputs";
import { componentMethods } from "../../../../../starstream-ledger-krs/kink/rpc-interface/component-methods";
import { packageDirectory, parseExactJson, runDefinition } from "../../../../krs-run";
import { encodeUnsignedEventAmount } from "../../handoffs/application-event";
import { bytes, encodeSnapshot, methodSet, normalizeSnapshot, outputInput, transaction, type Output, type Snapshot } from "../../handoffs/ledger-snapshot";
import { observeGuest } from "../guest";

const ledger = join(packageDirectory, "../starstream-ledger-krs");
const configuration = join(ledger, "Cargo.toml");
const component = join(import.meta.dir, "generated/spinner.component.wasm");
const capturePath = join(import.meta.dir, "native-ledger.json");
const publicationObserver = Bun.env.STARSTREAM_NATIVE_PUBLICATION_ORACLE ??
  join(ledger, "kink/publication/generated/observe-publication");

type Capture = {
  account: string; contract: string; digest: string; fee: number; balance: number; budget: number;
  output: Snapshot; required_signers: number[]; spin: string; fail: string; get: string;
};

function ledgerRun(facet: string, input: Record<string, unknown>) {
  const cells = runDefinition("starstream-ledger-krs", facet, "--manifest-path", configuration,
    ...Object.entries(input).flatMap(([name, term]) => ["--input", `${name}=${JSON.stringify(term)}`])).cells;
  assert.ok(cells);
  assert.deepEqual(cells.k, { $seq: [] });
  return cells;
}

function nativeCapture(wasm: Uint8Array): Capture {
  const run = Bun.spawnSync([publicationObserver, "--spinner-rpc"], { stdin: wasm });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  return parseExactJson(run.stdout.toString()) as Capture;
}

function outputView(reference: unknown, output: Output, get: string) {
  return { reference, output: normalizeSnapshot(output), spin: { returns: false },
    fail: { kind: "explicit-error" }, get };
}

async function replay(source: Buffer, wasm: Uint8Array, capture: Capture) {
  assert.deepEqual(capture.required_signers, []);
  const payer = bytes(capture.account);
  const funded = ledgerRun("funding", {
    PGM: { Fund: { account: payer, nonce: 1, amount: capture.balance } }, ADMIN: payer, SIGNERS: [payer],
  });
  const accounts = accountsFromWire(funded.accounts as AccountWire);
  assert.deepEqual(accounts, [[payer, { Balance: { nonce: 0, balance: capture.balance } }]]);
  const digest = bytes(new Bun.CryptoHasher("sha256").update(wasm).digest("hex"));
  assert.deepEqual(digest, bytes(capture.contract));
  const policy = ledgerRun("rpc-interface", { PGM: "Interfaces", INSTANCES: componentMethods(wasm) }).rpc;
  assert.ok(policy && typeof policy === "object" && "Derived" in policy);
  const installed = ledgerRun("publication", {
    PGM: { Publish: { digest, component: bytes(wasm.toHex()), rpc: policy, nonce: 2, fee: capture.fee } },
    PUBLISHER: payer, ACCOUNTS: { $map: accounts }, BLOCKS: funded.blocks,
  });
  assert.deepEqual(installed.result, { Stored: { digest } });
  const ready = accountsFromWire(installed.accounts as AccountWire);
  assert.deepEqual(ready, [[payer, { Balance: { nonce: 2, balance: capture.balance - capture.fee } }]]);
  const contracts = { $map: installed.contracts };
  assert.deepEqual(ledgerRun("read", {
    PGM: { GetContract: { digest } }, CONTRACTS: contracts,
  }).result, { Component: { component: bytes(wasm.toHex()) } });

  const output = encodeSnapshot(capture.output);
  const reference = transaction(capture.digest);
  const submitted = ledgerRun("submit", {
    PGM: { Submit: { digest: reference.Transaction.digest, inputs: [], outputs: [output],
      events: [], nonces: { $map: [[payer, 3]] }, required_signers: [] } },
    ...submissionAccounts(ready), ADMIN: payer, SIGNERS: [payer], BLOCKS: installed.blocks,
  });
  assert.equal(submitted.outcome, "accepted");
  const [live] = submitted.live as [[unknown, { Unspent: { coroutine: unknown; output: Output } }]];
  assert.deepEqual(live[0], reference);
  assert.deepEqual(live[1].Unspent.coroutine, reference);
  const selected = outputInput(live[1].Unspent.output);
  assert.deepEqual(normalizeSnapshot(selected), normalizeSnapshot(output));
  const rpc = ledgerRun("read", {
    PGM: { GetRpcInterface: { reference } }, CONTRACTS: contracts, LIVE: { $map: [[reference, {
      Unspent: { ...live[1].Unspent, output: selected },
    }]] },
  }).result as { RpcInterface?: { interface: { Instance: { name: string; methods: { Freestanding: { name: string } }[] } } } };
  assert.ok(rpc.RpcInterface);
  const { name, methods } = rpc.RpcInterface.interface.Instance;
  assert.equal(name, selected.Snapshot.instance);
  const rpcMethods = methods.map(method => method.Freestanding.name).sort();
  assert.deepEqual(rpcMethods, ["fail", "get", "spin"]);
  const read = ledgerRun("read", {
    PGM: { GetInput: { reference } }, TRANSACTIONS: { $map: submitted.published },
  }).result as { Output: { output: Output } };
  assert.deepEqual(normalizeSnapshot(read.Output.output), normalizeSnapshot(selected));

  const { constructor, fail, get } = await observeGuest(source);
  assert.equal(constructor.point, 1);
  assert.deepEqual(constructor.storage, { n: 0 });
  assert.ok(selected.Snapshot.storage.$hex.startsWith("0100"));
  type Methods = "End" | { Method: { name: string; rest: Methods } };
  const guestMethods = [];
  for (let link = constructor.methods as Methods; link !== "End"; link = link.Method.rest) {
    guestMethods.push(link.Method.name);
  }
  assert.deepEqual([...guestMethods].sort(), rpcMethods);
  assert.deepEqual(methodSet(capture.output.methods), guestMethods.map(name => {
    const hash = Buffer.from(new Bun.CryptoHasher("sha256").update(name).digest());
    return [0, 8, 16, 24].map(offset => hash.readBigUInt64LE(offset).toString()).join(":");
  }).sort());
  assert.deepEqual(fail.cells.guest_outcome, { Trapped: { kind: "explicit-error" } });
  const result = (get.cells.guest_outcome as { Returned: { ty: string; value: number } }).Returned;
  assert.equal(result.ty, "U64");
  return outputView(reference, selected, encodeUnsignedEventAmount(result.value));
}

const request = await Bun.stdin.json() as { protocol: string; inputs: {
  source: { $hex: string }; entry_path: string; fixture_arguments: number[];
} };
assert.equal(request.protocol, "kink-implementation/6");
assert.equal(request.inputs.entry_path, "spinner.star");
const source = Buffer.from(request.inputs.source.$hex, "hex");
assert.equal(new Bun.CryptoHasher("sha256").update(source).digest("hex"),
  "6edba21983990b6c09f2a4c756847699c17f6711009e852855fe0deb730ce55f");
const captureText = await Bun.file(capturePath).text();
assert.deepEqual(request.inputs.fixture_arguments,
  [...new Bun.CryptoHasher("sha256").update(captureText).digest()]);
const capture = parseExactJson(captureText) as Capture;
const wasm = await Bun.file(component).bytes();
assert.equal(new Bun.CryptoHasher("sha256").update(wasm).digest("hex"), capture.contract);
let observation;
if (Bun.argv.includes("--native")) {
  const observed = nativeCapture(wasm);
  assert.deepEqual(observed, capture);
  observation = outputView(transaction(observed.digest), encodeSnapshot(observed.output), observed.get);
} else {
  observation = await replay(source, wasm, capture);
}
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
