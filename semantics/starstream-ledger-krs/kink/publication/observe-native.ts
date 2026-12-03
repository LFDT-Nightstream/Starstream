import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { join } from "node:path";
import { derivedInterface, unsupportedParameter } from "../rpc-interface/component-methods";
import { blocksFromNative, type Block, type NativeBlock } from "../block-actions";
import { accountsFromWire, fixtureAdmin, type AccountWire, type Accounts, type Bytes } from "../funding/account-inputs";
type Published = { Contract: { component: Bytes; interfaces: unknown[] } };
type ContractEntries = [Bytes, Published][];
export type AccountView = { nonce: number; balance: number; height: number };
type Request = { Publish: { digest: Bytes; component: Bytes; nonce: number; fee: number } };
type PublicationCase = {
  component: string;
  balance: number;
  nonce: number;
  prepublish_nonce?: number;
  rpc_instance?: string;
};
type NativeRpc = { instance: string; wit: string; encoded_wit: string; output: { transaction: string; index: number } };
export type Observation = {
  status: number; body: string; location: string | null; digest: string; encoded_digest: string;
  component: string; exports: string[]; envelope_bytes: number; lookup_status: number; stored_component: string | null;
  before: AccountView; after: AccountView; before_blocks: NativeBlock[]; after_blocks: NativeBlock[]; rpc: NativeRpc | null;
};
export function fixtureAccounts(account: Omit<AccountView, "height"> | null): Accounts {
  if (account === null) return [];
  const { nonce, balance } = account;
  return [[fixtureAdmin, { Balance: { nonce, balance } }]];
}

export function fixtureAccountInputs(account: Omit<AccountView, "height"> | null): string {
  const publisher = `{ "$hex" = "${fixtureAdmin.$hex}" }`;
  const entries = account === null ? "[]" :
    `[[${publisher}, { Balance = { nonce = ${account.nonce}, balance = ${account.balance} } }]]`;
  return `PUBLISHER = ${publisher}\nACCOUNTS = { "$map" = ${entries} }`;
}

export const initialBalance = 1 << 20;
export const rpcFixture = { digest: "dadd1e866d49979c7586f9b2a7bc1872fe7cff8e5044ce44bed001b1a3040e75", instance: "counter" };

export function published<Result = Observation>(mode: "--wat" | "--component" | "--publication-case" | "--score-http-publication" | "--funding-saturation" | "--funding-authority", input: Buffer): Result {
  const oracle = Bun.env.STARSTREAM_NATIVE_PUBLICATION_ORACLE ?? join(import.meta.dir, "generated/observe-publication");
  const run = Bun.spawnSync([oracle, mode], { stdin: input, stdout: "pipe", stderr: "pipe" });
  strictEqual(run.exitCode, 0, run.stderr.toString());
  return JSON.parse(run.stdout.toString()) as Result;
}

export function publishCase(inputs: PublicationCase): Observation {
  return published("--publication-case", Buffer.from(JSON.stringify(inputs)));
}

async function storedInterfaces(native: Observation): Promise<unknown[]> {
  if (native.rpc === null) {
    deepStrictEqual(native.exports, []);
    return [];
  }
  strictEqual(native.digest, rpcFixture.digest);
  strictEqual(native.rpc.instance, rpcFixture.instance);
  strictEqual(native.rpc.output.index, 0);
  strictEqual(native.rpc.wit, await Bun.file(join(import.meta.dir, "cases/rpc_get_utxo_wit.wit.json")).json());
  const policy = derivedInterface(native.rpc.instance, Buffer.from(native.rpc.encoded_wit, "hex"));
  ok("Derived" in policy);
  return policy.Derived.instances;
}

if (import.meta.main) {
  const { protocol, inputs } = await Bun.stdin.json() as {
    protocol: string;
    inputs: { publisher: Bytes; accounts: AccountWire; blocks: Block[]; request: Request; contracts?: ContractEntries };
  };
  strictEqual(protocol, "kink-implementation/6");
  const { Publish: request } = inputs.request;
  deepStrictEqual(inputs.publisher, fixtureAdmin);
  const accounts = accountsFromWire(inputs.accounts);
  strictEqual(accounts.length, 1);
  const [[key, { Balance: { nonce, balance } }]] = accounts;
  deepStrictEqual(key, inputs.publisher);
  ok(typeof nonce === "number" && typeof balance === "number");
  const seeded = inputs.contracts !== undefined;
  const native = publishCase({
    component: request.component.$hex,
    balance: seeded ? initialBalance : balance,
    nonce: request.nonce,
    prepublish_nonce: seeded ? nonce : undefined,
    rpc_instance: request.digest.$hex === rpcFixture.digest ? rpcFixture.instance : undefined,
  });
  strictEqual(native.digest, request.digest.$hex);
  strictEqual(native.envelope_bytes, request.fee);
  deepStrictEqual(native.before, { nonce, balance, height: inputs.blocks.length });
  deepStrictEqual(blocksFromNative(native.before_blocks, native.before.height), inputs.blocks);
  const digest = { $hex: native.digest };
  const contracts: { $map: ContractEntries } = { $map: [] };
  if (native.stored_component !== null) {
    strictEqual(native.lookup_status, 200);
    strictEqual(native.stored_component, request.component.$hex);
    contracts.$map.push([digest, {
      Contract: { component: { $hex: native.stored_component }, interfaces: await storedInterfaces(native) },
    }]);
  } else {
    strictEqual(native.lookup_status, 404);
  }
  let result: unknown;
  if (native.status === 201) {
    strictEqual(native.body, native.encoded_digest);
    strictEqual(native.location, `/contracts/${native.encoded_digest}`);
    ok(native.stored_component);
    result = { Stored: { digest } };
  } else if (native.status === 400) {
    ok(native.body.startsWith("failed to build contract WIT: "));
    result = { RpcRejected: { policy: unsupportedParameter(native.body.slice("failed to build contract WIT: ".length)) } };
  } else if (native.status === 409) {
    if (native.body === `contract \`${native.encoded_digest}\` already exists`) {
      deepStrictEqual(contracts.$map, inputs.contracts);
      result = { Duplicate: { digest } };
    } else {
      const stale = /^nonce must be higher than (\d+), got (\d+)$/.exec(native.body);
      ok(stale, native.body);
      result = { NonceTooLow: { previous: Number(stale[1]), requested: Number(stale[2]) } };
    }
  } else {
    strictEqual(native.status, 402);
    const price = /^balance insufficient, required at least (\d+), available (\d+)$/.exec(native.body);
    ok(price, native.body);
    result = { InsufficientBalance: { required: Number(price[1]), available: Number(price[2]) } };
  }
  console.log(JSON.stringify({ end: "final", cells: { accounts: { $map: fixtureAccounts(native.after) }, blocks: blocksFromNative(native.after_blocks, native.after.height), result, contracts }, readings: [] }));
}
