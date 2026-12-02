import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { isDeepStrictEqual } from "node:util";
import { admin, authority, authoritySigners, cells, fundingRequest, fundingResult, original, readResult, saturation, type Block, type Request } from "./native";
import { accountsFromWire, exactQuantity, type AccountWire, type Bytes, type WireQuantity } from "./account-inputs";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { request: Request; admin: Bytes; signers: Bytes[]; admin_nonce: number; accounts: AccountWire; blocks: (Block | { Funded: { account: Bytes; nonce: WireQuantity; amount: WireQuantity } })[] };
};
strictEqual(protocol, "kink-implementation/6");
deepStrictEqual(inputs.admin, admin);
const { request, admin_nonce, accounts, blocks } = inputs;
const start = { admin_nonce, accounts: accountsFromWire(accounts), blocks: blocks.map((block): Block =>
  "Funded" in block
    ? { Funded: { ...block.Funded, nonce: exactQuantity(block.Funded.nonce), amount: exactQuantity(block.Funded.amount) } }
    : block,
) };
const matchesStart = (state: Parameters<typeof cells>[0]) => isDeepStrictEqual(cells(state), start);
let observed;
let result;
if (typeof request === "object" && "Fund" in request) {
  const matchesFund = (candidate: ReturnType<typeof saturation>) =>
    isDeepStrictEqual(fundingRequest(candidate), request) && matchesStart(candidate.before);
  const frame = isDeepStrictEqual(inputs.signers, [admin])
    ? (await original()).funding.find(matchesFund) ?? [saturation()].find(matchesFund)
    : authority().find((candidate) => isDeepStrictEqual(authoritySigners(candidate), inputs.signers) && matchesFund(candidate));
  ok(frame, "The decoded funding request and prestate must match a native frame");
  observed = frame.after;
  result = fundingResult(frame);
} else {
  deepStrictEqual(inputs.signers, []);
  const reference = await original();
  observed = [reference.initial_account, reference.after_unfunded, reference.after_publication,
    ...reference.funding.flatMap((frame) => [frame.before, frame.after])].find(matchesStart);
  ok(observed, "Account read prestate must match a native frame");
  result = readResult(request, observed);
}
const after = cells(observed);
console.log(JSON.stringify({
  end: "final", cells: { ...after, accounts: { $map: after.accounts }, result }, readings: [],
}));
