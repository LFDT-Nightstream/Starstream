import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { checkout } from "../../../starstream-krs/native-revision";
import { blocksFromNative, type Block, type NativeBlock } from "../block-actions";
import { published } from "../publication/observe-native";
import { exactQuantity as quantity, type Accounts, type Bytes, type Quantity } from "./account-inputs";

export const revision = checkout;
export const admin = { $hex: "2152f8d19b791d24453242e15f2eab6cb7cffa7b6a5ed30097960e069881db12" };
export const scoreDigest = "2d20c7de85815c0a6ead182df326a94b8c0293caccbd5a5f564802d9095cfd6e";
const scoreCase = new URL("../publication/score-http/cases/score-nonce-1.json", import.meta.url);

export type { Block } from "../block-actions";
export type NativeState = {
  account: { balance: string; nonce: number } | null;
  admin_nonce: number; height: number; blocks: NativeBlock[];
};
export type Fund = {
  account: string; nonce: number; amount: string; status: number; body: string;
  before: NativeState; after: NativeState;
};
export type AuthorityProbe = Fund & { signers: string[] | null };
export type Original = {
  initial_account: NativeState; after_unfunded: NativeState; after_publication: NativeState;
  funding: [Fund, Fund, Fund];
};
export type Request =
  { Fund: { account: Bytes; nonce: Quantity; amount: Quantity } } |
  { GetAccount: { account: Bytes } } | "GetHeight" | { GetBlock: { height: number } };

const bytes = ($hex: string): Bytes => ({ $hex });

export async function original(): Promise<Original> {
  const score = (await Bun.file(scoreCase).json()).Publish;
  const component = Buffer.from(score.component.$hex, "hex");
  strictEqual(new Bun.CryptoHasher("sha256").update(component).digest("hex"), scoreDigest);
  const result = published<Original>("--score-http-publication", component);
  deepStrictEqual(result.funding.map(({ status }) => status), [200, 409, 200]);
  deepStrictEqual(result.initial_account, result.after_unfunded);
  return result;
}

export function authority() {
  const [other, multiple, unsigned] = published<[AuthorityProbe, AuthorityProbe, AuthorityProbe]>("--funding-authority", Buffer.alloc(0));
  deepStrictEqual([other.status, multiple.status, unsigned.status], [403, 400, 400]);
  ok(other.signers?.length === 1 && other.signers[0] !== admin.$hex);
  deepStrictEqual(multiple.signers, [admin.$hex, other.signers[0]]);
  strictEqual(unsigned.signers, null);
  for (const frame of [other, multiple, unsigned]) deepStrictEqual(frame.after, frame.before);
  return [other, multiple] as const;
}

export function authoritySigners(frame: AuthorityProbe): Bytes[] {
  ok(frame.signers, "Expected an authenticated funding request");
  return frame.signers.map(bytes);
}

export function saturation(): Fund {
  const result = published<Fund>("--funding-saturation", Buffer.alloc(0));
  strictEqual(result.status, 200);
  return result;
}

export function cells(state: NativeState): { admin_nonce: number; accounts: Accounts; blocks: Block[] } {
  const accounts: Accounts = state.account === null ? [] : [
    [admin, { Balance: { nonce: state.account.nonce, balance: quantity(state.account.balance) } }],
  ];
  const blocks = blocksFromNative(state.blocks, state.height);
  return { admin_nonce: state.admin_nonce, accounts, blocks };
}

export function fundingRequest(frame: Fund): Request {
  return { Fund: { account: bytes(frame.account), nonce: frame.nonce, amount: quantity(frame.amount) } };
}

export function fundingResult(frame: Fund) {
  if (frame.status === 200) return { Credited: { account: bytes(frame.account) } };
  if (frame.status === 403) {
    const match = /^signer `([0-9a-f]{64})` is not the admin account$/.exec(frame.body);
    ok(match, frame.body);
    return { NotAdmin: { signer: bytes(match[1]) } };
  }
  if (frame.status === 400) {
    const match = /^expected exactly one signer, got (\d+)$/.exec(frame.body);
    ok(match, frame.body);
    return { InvalidSignerCount: { count: quantity(match[1]) } };
  }
  strictEqual(frame.status, 409);
  const match = /^nonce must be higher than (\d+), got (\d+)$/.exec(frame.body);
  ok(match, frame.body);
  return { NonceTooLow: { previous: quantity(match[1]), requested: quantity(match[2]) } };
}

export function readResult(request: Exclude<Request, { Fund: unknown }>, state: NativeState) {
  if (request === "GetHeight") return { Height: { height: state.height } };
  if ("GetAccount" in request) {
    deepStrictEqual(request.GetAccount.account, admin);
    const record = cells(state).accounts[0]?.[1];
    return record ? { AccountFound: { account: record } } : { AccountAbsent: { key: admin } };
  }
  const height = request.GetBlock.height;
  if (height >= 0 && height < state.height) {
    return { BlockFound: { action: cells(state).blocks[height] } };
  }
  // The observer also reads the first two absent blocks at each snapshot.
  ok(height === state.height || height === state.height + 1);
  return { BlockAbsent: { height } };
}
