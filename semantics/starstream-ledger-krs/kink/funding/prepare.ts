import { join } from "node:path";
import { admin, authority, authoritySigners, cells, fundingRequest, original, revision, saturation, type NativeState, type Request } from "./native";

const reference = await original();
const [first, retry, topUp] = reference.funding;
const limit = saturation();
const [nonAdmin, multiple] = authority();
type Case = { id: string; request: Request; state: NativeState; source: string; signers?: ReturnType<typeof authoritySigners> };
const cases: Case[] = [
  { id: "unfunded-account", request: { GetAccount: { account: admin } }, state: reference.after_unfunded, source: "315–324, 354–363" },
  { id: "initial-height", request: "GetHeight", state: reference.initial_account, source: "307–308" },
  { id: "initial-block-zero", request: { GetBlock: { height: 0 } }, state: reference.initial_account, source: "326–327" },
  { id: "initial-block-one", request: { GetBlock: { height: 1 } }, state: reference.initial_account, source: "328–329" },
  { id: "first-funding", request: fundingRequest(first), state: first.before, source: "375–403" },
  { id: "reused-admin-nonce", request: fundingRequest(retry), state: retry.before, source: "418–432" },
  { id: "funding-block", request: { GetBlock: { height: 1 } }, state: first.after, source: "405–416" },
  { id: "top-up", request: fundingRequest(topUp), state: topUp.before, source: "452–461" },
  { id: "post-publish-account", request: { GetAccount: { account: admin } }, state: reference.after_publication, source: "525–536" },
  { id: "post-publish-height", request: "GetHeight", state: reference.after_publication, source: "522–523" },
  { id: "publication-block", request: { GetBlock: { height: 3 } }, state: reference.after_publication, source: "538–539" },
  { id: "next-block-absent", request: { GetBlock: { height: 4 } }, state: reference.after_publication, source: "540–541" },
  { id: "authenticated-non-admin", request: fundingRequest(nonAdmin), state: nonAdmin.before, source: "authored native funding signed by a non-admin", signers: authoritySigners(nonAdmin) },
  { id: "authenticated-multiple-signers", request: fundingRequest(multiple), state: multiple.before, source: "authored native funding signed by the admin and a second account", signers: authoritySigners(multiple) },
  { id: "saturating-credit", request: fundingRequest(limit), state: limit.before, source: "authored native saturating-credit control" },
];
type Literal = number | string | Literal[] | { [key: string]: Literal };
function inline(value: Literal): string {
  if (Array.isArray(value)) return "[" + value.map(inline).join(", ") + "]";
  if (typeof value === "object") {
    return "{ " + Object.entries(value).map(([key, field]) => JSON.stringify(key) + " = " + inline(field)).join(", ") + " }";
  }
  return JSON.stringify(value);
}

for (const { id, request, state, source, signers } of cases) {
  const { admin_nonce, accounts, blocks } = cells(state);
  const inputs: Record<string, Literal> = {
    PGM: request, ADMIN: admin,
    SIGNERS: signers ?? (typeof request === "object" && "Fund" in request ? [admin] : []),
    ADMIN_NONCE: admin_nonce, ACCOUNTS: { $map: accounts }, BLOCKS: blocks,
  };
  const bindings = Object.entries(inputs).map(([name, term]) => name + " = " + inline(term)).join("\n");
  const foundBy = source.startsWith("authored native ") ? source : "starstream-ledger/tests/ledger.rs::http:" + source;
  const reason = "Decoded ledger input and account/block state observed at " + revision;
  await Bun.write(join(import.meta.dir, "cases", id + ".toml"),
    "[inputs]\n" + bindings + "\n\n[provenance]\nfound_by = " + JSON.stringify(foundBy) + "\nreason = " + JSON.stringify(reason) + "\n");
}
