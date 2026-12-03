import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { parseExactJson, runDefinition } from "../../../../krs-run";
import { invokeExport } from "../../../../interpret/run";
import { readToml } from "../../../../kink-evidence";
import { accountsFromWire, publicationInputs, submissionAccounts, type Accounts } from "../../../../../starstream-ledger-krs/kink/funding/account-inputs";
import { admin, type Block, type Request } from "../../../../../starstream-ledger-krs/kink/funding/native";
import { capturedCheckpoint, type Checkpoint } from "../../handoffs/guest-transaction";
import { entry, exportName } from "../fixture";
import { hostExecutionTrace } from "../guest-observation";
import { checkGraph } from "../load-terminal/guest";
import {
  bytes, decimal, encodeSnapshot, methodSet, normalizeSnapshot, outputInput, SETUP, setup, transaction,
  type Bytes, type Capture, type Output, type OutputReference, type Rejection, type WireInt,
} from "./capture";

const ledger = resolve(import.meta.dir, "../../../../../starstream-ledger-krs");
type MapWire<K, V> = [K, V][] | Record<string, never>;
type Contents = {
  Contents: {
    inputs: OutputReference[]; outputs: Output[]; events: unknown[];
    nonces: MapWire<Bytes, WireInt>; required_signers: unknown[];
  };
};
type LiveEntry = { Unspent: { coroutine: OutputReference; output: Output } };
type LedgerBlock = Block | { Submitted: { digest: Bytes } };
type State = {
  live: MapWire<OutputReference, LiveEntry>;
  published: MapWire<Bytes, Contents>;
  tips: MapWire<OutputReference, OutputReference>;
  account_nonces: MapWire<Bytes, number>;
  blocks: LedgerBlock[];
};
type AccountState = { accounts: Accounts; admin_nonce: number; blocks: Block[] };

function entries<K, V>(wire: MapWire<K, V>): [K, V][] {
  if (Array.isArray(wire)) return wire;
  deepStrictEqual(wire, {});
  return [];
}

function find<K, V>(map: MapWire<K, V>, key: K): V | undefined {
  return entries(map).find(([current]) => Bun.deepEquals(key, current))?.[1];
}

function runLedger(facet: string, inputs: Record<string, unknown>) {
  const dir = mkdtempSync(join(tmpdir(), "starstream-score-ledger-"));
  try {
    const path = join(dir, "input.json");
    writeFileSync(path, JSON.stringify({ inputs }));
    const runner = Bun.spawnSync([Bun.env.KRS ?? "krs", "run", "--package", "starstream-ledger-krs",
      "--definition", facet, "--case", path, "--output", "end"], { cwd: ledger, stdout: "pipe", stderr: "pipe" });
    strictEqual(runner.exitCode, 0, runner.stderr.toString());
    const result = parseExactJson(runner.stdout.toString()) as { class: string; reason?: string; cells: Record<string, unknown> };
    deepStrictEqual(result.cells.k, { $seq: [] });
    return result;
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

function fund(request: Request, state: AccountState) {
  const { cells } = runLedger("funding", {
    PGM: request, SIGNERS: [admin], ADMIN: admin, ADMIN_NONCE: state.admin_nonce,
    ACCOUNTS: { $map: state.accounts }, BLOCKS: state.blocks,
  });
  return { state: {
    accounts: accountsFromWire(cells.accounts as Parameters<typeof accountsFromWire>[0]),
    admin_nonce: cells.admin_nonce as number, blocks: cells.blocks as Block[],
  }, result: cells.result };
}

async function publishScore(requested: number, state: AccountState) {
  const request = await Bun.file(join(ledger, "kink/publication/score-http/cases", `score-nonce-${requested}.json`)).json();
  const { cells } = runLedger("publication", {
    PGM: request, ...publicationInputs(state.accounts, admin), BLOCKS: state.blocks,
  });
  return {
    result: cells.result,
    accounts: accountsFromWire(cells.accounts as Parameters<typeof accountsFromWire>[0]),
    blocks: cells.blocks as Block[],
    contracts: cells.contracts as MapWire<Bytes, unknown>,
  };
}

async function fundingFixture(id: string) {
  const { inputs } = await readToml<{ inputs: {
    PGM: Request; ADMIN: Bytes; ADMIN_NONCE: number; ACCOUNTS: { $map: Accounts }; BLOCKS: Block[];
  } }>(join(ledger, "kink/funding/cases", id + ".toml"));
  deepStrictEqual(inputs.ADMIN, admin);
  return { request: inputs.PGM, before: {
    admin_nonce: inputs.ADMIN_NONCE, accounts: inputs.ACCOUNTS.$map, blocks: inputs.BLOCKS,
  } };
}

async function publishedScore(capture: Capture) {
  deepStrictEqual(bytes(capture.account), admin);
  const [first, retry, topUp, postPublication] = await Promise.all(
    ["first-funding", "reused-admin-nonce", "top-up", "post-publish-account"].map(fundingFixture),
  );
  const unfunded = await publishScore(1, first.before);
  deepStrictEqual(unfunded.result, { AccountNotFound: { publisher: admin } });
  deepStrictEqual(unfunded.accounts, first.before.accounts);
  deepStrictEqual(unfunded.blocks, first.before.blocks);
  deepStrictEqual(entries(unfunded.contracts), []);

  const funded = fund(first.request, first.before);
  deepStrictEqual(funded.state, retry.before);
  deepStrictEqual(funded.result, { Credited: { account: admin } });
  const repeated = fund(retry.request, funded.state);
  deepStrictEqual(repeated.state, funded.state);
  deepStrictEqual(repeated.result, { NonceTooLow: { previous: 1, requested: 1 } });

  const refused = await publishScore(1, repeated.state);
  deepStrictEqual(refused.result, { InsufficientBalance: { required: 10021, available: 9021 } });
  const consumed = { ...repeated.state, accounts: refused.accounts, blocks: refused.blocks };
  deepStrictEqual(consumed, topUp.before);
  deepStrictEqual(entries(refused.contracts), []);
  const stale = await publishScore(1, consumed);
  deepStrictEqual(stale.result, { NonceTooLow: { previous: 1, requested: 1 } });
  deepStrictEqual(stale.accounts, consumed.accounts);
  deepStrictEqual(stale.blocks, consumed.blocks);
  deepStrictEqual(entries(stale.contracts), []);
  const toppedUp = fund(topUp.request, consumed);
  deepStrictEqual(toppedUp.result, { Credited: { account: admin } });

  const published = await publishScore(2, toppedUp.state);
  deepStrictEqual(published.result, { Stored: { digest: bytes(capture.created.digest) } });
  deepStrictEqual(published.blocks, postPublication.before.blocks);
  deepStrictEqual(published.accounts, postPublication.before.accounts);
  return {
    contracts: { $map: entries(published.contracts) },
    blocks: published.blocks,
    ...submissionAccounts(published.accounts),
  };
}

function submission(digest: string, inputs: OutputReference[], outputs: Output[], nonce?: number) {
  return { Submit: { digest: bytes(digest), inputs, outputs, events: [],
    nonces: { $map: nonce === undefined ? [] : [[admin, nonce]] }, required_signers: { $set: [] } } };
}

type Submission = ReturnType<typeof submission>;

function liveInputs(state: State) {
  return { $map: entries(state.live).map(([reference, { Unspent: { coroutine, output } }]) =>
    [reference, { Unspent: { coroutine, output: outputInput(output) } }]) };
}

function stateInputs(state: State) {
  return {
    LIVE: liveInputs(state), PUBLISHED: publishedTransactions(state), TIPS: { $map: entries(state.tips) },
    ACCOUNT_NONCES: { $map: entries(state.account_nonces) }, BLOCKS: state.blocks,
  };
}

function normalizeState(state: State) {
  return {
    live: entries(state.live).map(([reference, { Unspent: { coroutine, output } }]) =>
      [reference, { coroutine, output: normalizeSnapshot(output) }]),
    published: entries(state.published).map(([digest, value]) => [digest, normalizeTransaction(digest.$hex, value)]),
    tips: entries(state.tips),
    account_nonces: entries(state.account_nonces),
    blocks: state.blocks,
  };
}

function submit(request: Submission, state: State) {
  const result = runLedger("submit", { PGM: request, SIGNERS: [admin], ...stateInputs(state) });
  const { live, published, tips, account_nonces, blocks } = result.cells as unknown as State;
  return { status: result.class, outcome: result.cells.outcome, reason: result.reason,
    state: { live, published, tips, account_nonces, blocks } };
}

function accepted(request: Submission, previous: State) {
  const end = submit(request, previous);
  strictEqual(end.status, "finished", end.reason);
  strictEqual(end.outcome, "accepted");
  return end.state;
}

function rejected(request: Submission, previous: State) {
  return rejectWithoutChanges(request, previous).reason;
}

function rejectWithoutChanges(request: Submission, previous: State) {
  const end = submit(request, previous);
  strictEqual(end.status, "refused");
  strictEqual(end.outcome, "rejected");
  deepStrictEqual(normalizeState(end.state), normalizeState(previous));
  ok(end.reason);
  return { reason: end.reason, state: end.state };
}

function read(request: unknown, inputs: Record<string, unknown>) {
  const end = runLedger("read", { PGM: request, ...inputs });
  strictEqual(end.class, "finished", end.reason);
  return end.cells.result;
}

function submittedHeight(state: State, digest: string) {
  const height = runLedger("funding", { PGM: "GetHeight", ADMIN: admin, BLOCKS: state.blocks })
    .cells.result as { Height: { height: number } };
  const block = runLedger("funding", {
    PGM: { GetBlock: { height: height.Height.height } }, ADMIN: admin, BLOCKS: state.blocks,
  }).cells.result;
  deepStrictEqual(block, { BlockFound: { action: { Submitted: { digest: bytes(digest) } } } });
  return height.Height.height;
}

function publishedTransactions(state: State) {
  return { $map: entries(state.published).map(([digest, { Contents }]) =>
    [digest, { Contents: {
      ...Contents, outputs: Contents.outputs.map(outputInput), nonces: { $map: entries(Contents.nonces) },
      required_signers: { $set: Contents.required_signers },
    } }]) };
}

function readTransaction(digest: string, state: State) {
  const result = read({ GetTransaction: { digest: bytes(digest) } }, {
    TRANSACTIONS: publishedTransactions(state),
  }) as { Published: { transaction: Contents } };
  return normalizeTransaction(digest, result.Published.transaction);
}

function normalizeTransaction(digest: string, { Contents }: Contents) {
  const { inputs, outputs, events, nonces, required_signers } = Contents;
  return { digest, inputs, outputs: outputs.map(normalizeSnapshot), events, nonces: entries(nonces), required_signers };
}

function u64Bytes(value: WireInt) {
  let integer = BigInt(decimal(value));
  ok(integer >= 0n && integer <= (1n << 64n) - 1n, "Expected an unsigned 64-bit value");
  const out = [];
  do {
    const byte = Number(integer & 127n);
    integer >>= 7n;
    out.push(byte | (integer === 0n ? 0 : 128));
  } while (integer !== 0n);
  return Buffer.from(out);
}

function capabilityWords(method: string): [string, string, string, string] {
  const digest = Buffer.from(new Bun.CryptoHasher("sha256").update(method).digest());
  return [digest.readBigUInt64LE(0), digest.readBigUInt64LE(8), digest.readBigUInt64LE(16), digest.readBigUInt64LE(24)]
    .map(String) as [string, string, string, string];
}

function logicalSnapshot(checkpoint: Checkpoint) {
  const methods: string[] = [];
  let current = checkpoint.methods;
  while (current !== "End") {
    methods.push(current.Method.name);
    current = current.Method.rest;
  }
  deepStrictEqual(Object.keys(checkpoint.storage).sort(), ["chips", "mult"]);
  const { chips, mult } = checkpoint.storage as { chips: WireInt; mult: WireInt };
  return {
    instance: "score-progress",
    methods,
    digests: methodSet(methods.map(capabilityWords)),
    fields: [String(checkpoint.point), decimal(chips), decimal(mult)],
  };
}

// Score's native storage export represents the yield tag and two application fields as
// signed LEB128 values, followed by two lowered continuation fields. The latter remain physical data.
function nativeStorageFields(hex: string) {
  const buffer = Buffer.from(bytes(hex).$hex, "hex");
  let offset = 0;
  const fields = [32, 64, 64, 32, 32].map(width => {
    let value = 0n;
    let shift = 0n;
    let current;
    do {
      ok(offset < buffer.length && shift < BigInt(width), "Invalid native Score storage fields");
      current = buffer[offset++];
      value |= BigInt(current & 127) << shift;
      shift += 7n;
    } while ((current & 128) !== 0);
    if ((current & 64) !== 0) value -= 1n << shift;
    strictEqual(BigInt.asIntN(width, value), value);
    return value.toString();
  });
  strictEqual(offset, buffer.length);
  return fields.slice(0, 3);
}

function freshGetter(artifact: unknown, checkpoint: Checkpoint, method: string) {
  const name = method.replaceAll("-", "_");
  const { methods: _methods, ...snapshot } = checkpoint;
  const handle = 0;
  const target = { Declared: { module: checkpoint.resource.Declared.module, kind: "Method",
    name: `${checkpoint.resource.Declared.name}::${name}` } };
  const end = runDefinition("starstream-interpret", "run", "--input", `PGM=${JSON.stringify(artifact)}`,
    "--input", `ENTRY=${JSON.stringify(entry)}`,
    "--input", `HYDRATED=${JSON.stringify([{ Snapshot: { id: handle, ...snapshot } }])}`,
    "--input", `ACTIONS=${JSON.stringify([{ CallResourceMethod: { handle, target, arguments: [] } }])}`);
  strictEqual(end.class, "finished", end.reason);
  strictEqual(end.cells.outcome, "completed");
  const trace = hostExecutionTrace(end.cells);
  deepStrictEqual(trace.application_events, []);
  deepStrictEqual(trace.instance_events.map(event => Object.keys(event)[0]), ["Load", "Enter", "Return"]);
  const [reading, ...extra] = end.cells.resource_call_results as {
    Returned: { ty: string; value: WireInt; resources: Record<string, { Live: Checkpoint }> };
  }[];
  deepStrictEqual(extra, []);
  strictEqual(reading.Returned.ty, "U64");
  deepStrictEqual(reading.Returned.resources[handle].Live, checkpoint);
  return u64Bytes(reading.Returned.value).toString("hex");
}

function liveGetter(
  reference: OutputReference, state: State, contracts: unknown,
  artifact: unknown, checkpoint: Checkpoint,
) {
  const live = find(state.live, reference);
  ok(live, "Expected a live output at the getter reference");
  const output = read({ GetInput: { reference } }, {
    TRANSACTIONS: publishedTransactions(state),
  }) as { Output: { output: Output } };
  const snapshot = normalizeSnapshot(live.Unspent.output);
  deepStrictEqual(normalizeSnapshot(output.Output.output), snapshot);

  const method = "get-chips";
  const { RpcInterface: { interface: iface } } = read({ GetRpcInterface: { reference } }, {
    LIVE: liveInputs(state), CONTRACTS: contracts,
  }) as { RpcInterface: { interface: { Instance: { name: string; methods: { Freestanding: { name: string } }[] } } } };
  strictEqual(iface.Instance.name, snapshot.instance);
  deepStrictEqual(iface.Instance.methods.find(({ Freestanding }) => Freestanding.name === method), {
    Freestanding: { name: method, parameters: [], result: { Present: { ty: { Unsigned: { width: 64 } } } } },
  });
  const logical = logicalSnapshot(checkpoint);
  ok(logical.methods.includes(method.replaceAll("-", "_")));
  strictEqual(snapshot.instance, logical.instance);
  deepStrictEqual(snapshot.methods, logical.digests);
  deepStrictEqual(nativeStorageFields(snapshot.storage), logical.fields);
  return { reference, snapshot, result: freshGetter(artifact, checkpoint, method) };
}

export async function replay(capture: Capture, source: Buffer) {
  deepStrictEqual(capture.required_signers, []);
  const { contracts, blocks, ACCOUNT_NONCES } = await publishedScore(capture);
  const artifact = await checkGraph(source);
  const script = invokeExport(artifact, { contract: entry, name: exportName, arguments: [] });
  strictEqual(script.class, "finished", script.reason);
  const { checkpoint } = capturedCheckpoint(script);
  deepStrictEqual(checkpoint.resource, { Declared: { module: entry, kind: "Utxo", name: "ScoreProgress" } });

  const [g0, g1] = [setup(0), setup(1)];
  const fresh = transaction(capture.published);
  const originalSetup = capture.genesis.map(encodeSnapshot);
  const setupTransaction: Contents = {
    Contents: { inputs: [], outputs: originalSetup, events: [], nonces: [], required_signers: [] },
  };
  const published: State["published"] = [[bytes(SETUP), setupTransaction]];
  const snapshotSetup = [g0, g1].map(reference => (read({ GetInput: { reference } }, {
    TRANSACTIONS: publishedTransactions({ published } as State),
  }) as { Output: { output: Output } }).Output.output).map(outputInput);
  deepStrictEqual(snapshotSetup.map(normalizeSnapshot), originalSetup.map(normalizeSnapshot));
  const initial: State = {
    live: [g0, g1].map((reference, index) => [reference, { Unspent: { coroutine: reference, output: snapshotSetup[index] } }]),
    tips: [[g0, g0], [g1, g1]], published, blocks, account_nonces: ACCOUNT_NONCES.$map as [Bytes, number][],
  };
  const created = encodeSnapshot(capture.created);
  const continued = encodeSnapshot({ ...capture.created, input: 0 });
  const rejectedDigests = capture.rejected_digests;
  const rejections = {} as Record<Rejection, string>;
  rejections.missing_nonce = rejected(submission(rejectedDigests.missing_nonce, [], [created]), initial);
  rejections.duplicate_input = rejected(submission(rejectedDigests.duplicate_input, [g0, g0], [created], 3), initial);
  const creation = submission(capture.published, [g0], [created], 3);
  const afterCreate = accepted(creation, initial);
  deepStrictEqual(afterCreate.account_nonces, [[admin, 3]]);
  const replay = rejectWithoutChanges(creation, afterCreate);
  strictEqual(replay.reason, "already-exists");
  rejections.reused_nonce = rejected(submission(rejectedDigests.reused_nonce, [g0], [], 3), afterCreate);
  rejections.spent_input = rejected(submission(rejectedDigests.spent_input, [g0], [], 4), afterCreate);

  const getters = [g1, fresh].map(reference => liveGetter(reference, afterCreate, contracts, artifact, checkpoint));
  const missing = encodeSnapshot({ ...capture.created, input: 1 });
  const changed = encodeSnapshot({ ...capture.created, input: 0, instance: "other" });
  rejections.missing_continuation = rejected(submission(rejectedDigests.missing_continuation, [g1], [missing], 4), afterCreate);
  rejections.changed_instance = rejected(submission(rejectedDigests.changed_instance, [g1], [changed], 4), afterCreate);
  const afterContinue = accepted(submission(capture.continued, [g1], [continued], 4), afterCreate);
  deepStrictEqual(afterContinue.account_nonces, [[admin, 4]]);
  return {
    setup: snapshotSetup.map(normalizeSnapshot),
    heights: { created: submittedHeight(afterCreate, capture.published), continued: submittedHeight(afterContinue, capture.continued) },
    submissions: {
      created: readTransaction(capture.published, afterCreate),
      continued: readTransaction(capture.continued, afterContinue),
    },
    latest: {
      setup0: find(afterCreate.tips, g0) ?? null,
      created: find(afterCreate.tips, fresh) ?? null,
      setup1: find(afterContinue.tips, g1) ?? null,
    },
    getters,
    duplicate_submission: {
      digest: creation.Submit.digest.$hex,
      reason: replay.reason,
      height: submittedHeight(replay.state, capture.published),
      account_nonce: find(replay.state.account_nonces, admin),
      record_unchanged: Bun.deepEquals(readTransaction(capture.published, replay.state),
        readTransaction(capture.published, afterCreate)),
      block_unchanged: Bun.deepEquals(replay.state.blocks, afterCreate.blocks),
      tips_unchanged: Bun.deepEquals(entries(replay.state.tips), entries(afterCreate.tips)),
    },
    rejections,
  };
}
