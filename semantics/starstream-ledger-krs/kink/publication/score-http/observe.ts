import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { blocksFromNative, type Block, type NativeBlock } from "../../block-actions";
import { derivedInterface } from "../../rpc-interface/component-methods";
import { accountsFromWire, fixtureAdmin, type AccountWire, type Bytes } from "../../funding/account-inputs";
import { fixtureAccounts, published, type AccountView } from "../observe-native";

export const target = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const sourceSha256 = "846dfd73eba0567c41caff7be98a47e544b15e07177d89c71f0fac0b9d4a2ff9";
export const componentSha256 = "2d20c7de85815c0a6ead182df326a94b8c0293caccbd5a5f564802d9095cfd6e";
const sha256 = (bytes: Uint8Array) => new Bun.CryptoHasher("sha256").update(bytes).digest("hex");

type Absent = { account: null; admin_nonce: number; blocks: []; height: number };
type Receipt = {
  status: number; body: string; digest: string; component: string | null;
  requested: number; fee: number; before: AccountView; after: AccountView; before_blocks: NativeBlock[]; after_blocks: NativeBlock[];
};
type Sequence = {
  publication: [Receipt, Receipt, Receipt];
  rpc: { instance: string; encoded_wit: string; status: 200 };
  initial_account: Absent;
  after_unfunded: Absent;
  unfunded_lookup_status: number;
};

export function observe(component: Buffer): Sequence {
  strictEqual(sha256(component), componentSha256);
  const result = published<Sequence>("--score-http-publication", component);
  deepStrictEqual(result.publication.map(({ status }) => status), [402, 409, 201]);
  // The native mode exits successfully only after it asserts the original status
  // and exact missing-account error on the signed nonce-1 request.
  deepStrictEqual(result.initial_account, { account: null, admin_nonce: 0, blocks: [], height: 0 });
  deepStrictEqual(result.after_unfunded, result.initial_account);
  strictEqual(result.unfunded_lookup_status, 404);
  strictEqual(result.rpc.status, 200);
  strictEqual(result.rpc.instance, "score-progress");
  return result;
}

if (import.meta.main) {
  const { protocol, inputs } = await Bun.stdin.json() as {
    protocol: string;
    inputs: { publisher: Bytes; accounts: AccountWire; blocks: Block[]; request: { Publish: { component: Bytes; digest: Bytes; nonce: number; fee: number } } };
  };
  strictEqual(protocol, "kink-implementation/6");
  const { Publish: request } = inputs.request;
  deepStrictEqual(inputs.publisher, fixtureAdmin);
  const { publication, rpc, initial_account, after_unfunded } = observe(Buffer.from(request.component.$hex, "hex"));
  const accounts = accountsFromWire(inputs.accounts);
  const { blocks } = inputs;
  if (accounts.length === 0) {
    const original = publication[0];
    deepStrictEqual(blocks, blocksFromNative(initial_account.blocks, initial_account.height));
    strictEqual(request.digest.$hex, original.digest);
    strictEqual(request.nonce, original.requested);
    strictEqual(request.fee, original.fee);
    console.log(JSON.stringify({
      end: "final", cells: {
        accounts: { $map: fixtureAccounts(after_unfunded.account) },
        contracts: { $map: [] }, blocks: blocksFromNative(after_unfunded.blocks, after_unfunded.height),
        result: { AccountNotFound: { publisher: inputs.publisher } },
      }, readings: [],
    }));
    process.exit(0);
  }
  strictEqual(accounts.length, 1);
  const [[key, { Balance: { nonce, balance } }]] = accounts;
  deepStrictEqual(key, inputs.publisher);
  const frame = publication.find((step) =>
    step.requested === request.nonce && step.before.nonce === nonce && step.before.balance === balance && step.before.height === blocks.length);
  ok(frame, "The request must select an independently observed original publication transition");
  deepStrictEqual(blocksFromNative(frame.before_blocks, frame.before.height), blocks);
  strictEqual(frame.digest, request.digest.$hex);
  strictEqual(frame.fee, request.fee);
  let result: unknown;
  const contracts = [];
  if (frame.status === 201) {
    strictEqual(frame.component, request.component.$hex);
    const policy = derivedInterface(rpc.instance, Buffer.from(rpc.encoded_wit, "hex"));
    ok("Derived" in policy);
    const { digest, component } = request;
    contracts.push([digest, { Contract: { component, interfaces: policy.Derived.instances } }]);
    result = { Stored: { digest } };
  } else if (frame.status === 402) {
    strictEqual(frame.component, null);
    const fee = /^balance insufficient, required at least (\d+), available (\d+)$/.exec(frame.body);
    ok(fee, frame.body);
    result = { InsufficientBalance: { required: Number(fee[1]), available: Number(fee[2]) } };
  } else {
    strictEqual(frame.status, 409);
    strictEqual(frame.component, null);
    const stale = /^nonce must be higher than (\d+), got (\d+)$/.exec(frame.body);
    ok(stale, frame.body);
    result = { NonceTooLow: { previous: Number(stale[1]), requested: Number(stale[2]) } };
  }
  console.log(JSON.stringify({ end: "final", cells: { accounts: { $map: fixtureAccounts(frame.after) }, blocks: blocksFromNative(frame.after_blocks, frame.after.height), result, contracts: { $map: contracts } }, readings: [] }));
}
