import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { join, resolve } from "node:path";
import { accountsFromWire, fixtureAdmin } from "../funding/account-inputs";
import { initialBalance, rpcFixture } from "../publication/observe-native";
import { history, readFromNative, reference, type Bytes, type Component, type Lookup, type Reference, type Snapshot, type Transaction } from "./native";

const here = import.meta.dir;
const workspace = resolve(here, "../..");
const directory = join(here, "cases");
const selector = "rpc_get_utxo_wit";
const nativeSource = `starstream-ledger/tests/ledger.rs::${selector}`;
const original = await Bun.file(join(workspace, "kink/publication/cases", `${selector}.json`)).json();
const { Publish: publish } = original;
strictEqual(publish.digest.$hex, rpcFixture.digest);

function run(facet: string, ...args: string[]) {
  const command = [Bun.env.KRS ?? "krs", "run", "--package", "starstream-ledger-krs", "--definition", facet, "--output", "end", ...args];
  const result = Bun.spawnSync(command, { cwd: workspace, stdout: "pipe", stderr: "pipe" });
  strictEqual(result.exitCode, 0, result.stderr.toString());
  const { cells } = JSON.parse(result.stdout.toString());
  deepStrictEqual(cells.k, { $seq: [] });
  return cells;
}

function map<T>(value: unknown): { $map: T[] } {
  if (Array.isArray(value)) return { $map: value as T[] };
  deepStrictEqual(value, {});
  return { $map: [] };
}

type LiveEntry = [Reference, { Unspent: { coroutine: Reference; output: Snapshot } }];
type SubmitState = {
  published: { $map: [Bytes, Transaction][] };
  live: { $map: LiveEntry[] };
  tips: { $map: [Reference, Reference][] };
  accountNonces: { $map: [Bytes, number][] };
};

function submit([digest, { Contents }]: [Bytes, Transaction], state: SubmitState): SubmitState {
  const nonceEntries = Contents.nonces.$map;
  strictEqual(nonceEntries.length, 1);
  const [signer, nonce] = nonceEntries[0];
  const accepted = run("submit", ...Object.entries({
    PGM: { Submit: { digest, ...Contents } },
    SIGNERS: [signer], ADMIN: signer,
    PUBLISHED: state.published, LIVE: state.live, TIPS: state.tips, ACCOUNT_NONCES: state.accountNonces,
  }).flatMap(([name, term]) => ["--input", `${name}=${JSON.stringify(term)}`]));
  strictEqual(accepted.outcome, "accepted", accepted.reason);
  const published = map<[Bytes, Transaction]>(accepted.published);
  ok(published.$map.some(([entry]) => entry.$hex === digest.$hex));
  const next = {
    published,
    live: map<LiveEntry>(accepted.live),
    tips: map<[Reference, Reference]>(accepted.tips),
    accountNonces: map<[Bytes, number]>(accepted.account_nonces),
  };
  deepStrictEqual(next.accountNonces.$map, [[signer, nonce]]);
  return next;
}

function modeledState(native: Lookup, created?: SubmitState): SubmitState {
  const [first, spend] = history(native);
  const [[signer]] = first[1].Contents.nonces.$map;
  const opening = created ?? submit(first, {
    published: { $map: [] }, live: { $map: [] }, tips: { $map: [] },
    accountNonces: { $map: [[signer, native.publishNonce]] },
  });
  const originalReference = { Transaction: { digest: first[0], index: 0 } };
  deepStrictEqual(opening.live.$map, [[originalReference, {
    Unspent: { coroutine: originalReference, output: first[1].Contents.outputs[0] },
  }]]);
  if (!spend) return opening;
  const closed = submit(spend, opening);
  deepStrictEqual(closed.live.$map, []);
  deepStrictEqual(closed.tips.$map, []);
  strictEqual(closed.published.$map.length, 2);
  return closed;
}

const cells = run("publication", "--case", `kink/publication/cases/${selector}.toml`);
deepStrictEqual(cells.result, { Stored: { digest: publish.digest } });
const contracts = map<[Bytes, Component]>(cells.contracts);
strictEqual(contracts.$map.length, 1);
const [[digest, entry]] = contracts.$map;
deepStrictEqual(digest, publish.digest);
deepStrictEqual(entry.Contract.component, publish.component);
ok(entry.Contract.interfaces.length);
deepStrictEqual(accountsFromWire(cells.accounts), [[fixtureAdmin, {
  Balance: { nonce: publish.nonce, balance: initialBalance - publish.fee },
}]]);
await Bun.write(join(directory, "published-component.json"), JSON.stringify(contracts, null, 2) + "\n");

const fixtures = [
  { id: selector, digest: rpcFixture.digest, instance: rpcFixture.instance, index: 0, status: 200, spend: false },
  { id: "missing-output", digest: rpcFixture.digest, instance: rpcFixture.instance, index: 1, status: 404, spend: false },
  { id: "missing-contract", digest: "aa".repeat(32), instance: rpcFixture.instance, index: 0, status: 404, spend: false },
  { id: "missing-instance", digest: rpcFixture.digest, instance: "absent", index: 0, status: 404, spend: false },
  { id: "spent-output", digest: rpcFixture.digest, instance: rpcFixture.instance, index: 0, status: 404, spend: true },
];
let originalLive: SubmitState | undefined;
for (const fixture of fixtures) {
  const native = readFromNative(entry.Contract.component.$hex, fixture.digest, fixture.instance, fixture.index, fixture.spend);
  strictEqual(native.status, fixture.status);
  if (fixture.spend) {
    ok(native.status === 404);
    strictEqual(native.error, "UTXO not found");
  }
  const input = reference(native);
  const reusesOriginal = fixture.id === "missing-output" || fixture.spend;
  const state = modeledState(native, reusesOriginal ? originalLive : undefined);
  if (fixture.id === selector) originalLive = state;
  const stem = fixture.id === "missing-output" ? selector : fixture.id;
  const transactions = { $map: history(native) };
  strictEqual(state.published.$map.length, transactions.$map.length);
  for (const [observedDigest, observed] of transactions.$map) {
    const [actual] = state.published.$map.filter(([modelDigest]) => modelDigest.$hex === observedDigest.$hex);
    ok(actual);
    const { nonces, ...members } = actual[1].Contents;
    const normalized = { Contents: { ...members, nonces: map<[Bytes, number]>(nonces) } };
    deepStrictEqual(normalized, observed);
  }
  if (fixture.id !== "missing-output") {
    await Bun.write(join(directory, `${stem}.json`), JSON.stringify(transactions, null, 2) + "\n");
    await Bun.write(join(directory, `${stem}.live.json`), JSON.stringify(state.live, null, 2) + "\n");
  }
  await Bun.write(join(directory, `${fixture.id}.toml`), `[inputs]
PGM = { GetRpcInterface = { reference = { Transaction = { digest = { "$hex" = "${input.Transaction.digest.$hex}" }, index = ${input.Transaction.index} } } } }
TRANSACTIONS = { "$data-file" = "${stem}.json" }
LIVE = { "$data-file" = "${stem}.live.json" }
CONTRACTS = { "$data-file" = "published-component.json" }

[provenance]
found_by = "${nativeSource}"
reason = "${fixture.id === selector ? "The original native transaction and KRS submission live output" : "Authored control using the original published component and native submission/query"}"
`);
  if (fixture.spend) {
    const check = `[inputs]
PGM = { GetInput = { reference = { Transaction = { digest = { "$hex" = "${input.Transaction.digest.$hex}" }, index = 0 } } } }
TRANSACTIONS = { "$data-file" = "../cases/${stem}.json" }
LIVE = { "$data-file" = "../cases/${stem}.live.json" }

[expect]
compare = []
halt = "stuck"
class = "finished"
`;
    await Bun.write(join(here, "checks/historical-after-spend.toml"), check);
  }
}
