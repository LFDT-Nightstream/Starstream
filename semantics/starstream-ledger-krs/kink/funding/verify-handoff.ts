import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { join, resolve } from "node:path";
import { accountsFromWire, publicationInputs, submissionAccounts, type Accounts } from "./account-inputs";
import { admin, cells, fundingRequest, original, type Block, type Request } from "./native";

const workspace = resolve(import.meta.dir, "../..");
function run(facet: string, inputs: Record<string, unknown>) {
  const bindings = Object.entries(inputs).flatMap(([name, term]) => ["--input", `${name}=${JSON.stringify(term)}`]);
  const command = [Bun.env.KRS ?? "krs", "run", "--package", "starstream-ledger-krs", "--definition", facet,
    "--output", "end", ...bindings];
  const result = Bun.spawnSync(command, { cwd: workspace, stderr: "pipe" });
  strictEqual(result.exitCode, 0, result.stderr.toString());
  const { cells } = JSON.parse(result.stdout.toString());
  deepStrictEqual(cells.k, { $seq: [] });
  return cells;
}

type AccountState = { accounts: Accounts; admin_nonce: number; blocks: Block[] };

function fund(request: Request, state: AccountState) {
  const result = run("funding", {
    PGM: request, SIGNERS: [admin], ADMIN: admin, ADMIN_NONCE: state.admin_nonce,
    ACCOUNTS: { $map: state.accounts }, BLOCKS: state.blocks,
  });
  return {
    state: { accounts: accountsFromWire(result.accounts), admin_nonce: result.admin_nonce, blocks: result.blocks } as AccountState,
    result: result.result,
  };
}

async function score(requested: number, state: AccountState) {
  const request = await Bun.file(join(workspace, "kink/publication/score-http/cases", `score-nonce-${requested}.json`)).json();
  return run("publication", { PGM: request, ...publicationInputs(state.accounts, admin), BLOCKS: state.blocks });
}

const reference = await original();
const [first, retry, topUp] = reference.funding;
const initial = { accounts: [], admin_nonce: 0, blocks: [] };
const unfunded = await score(1, initial);
deepStrictEqual(unfunded.result, { AccountNotFound: { publisher: admin } });
deepStrictEqual(accountsFromWire(unfunded.accounts), initial.accounts);
deepStrictEqual(unfunded.contracts, {});
deepStrictEqual(unfunded.blocks, initial.blocks);

const funded = fund(fundingRequest(first), initial);
deepStrictEqual(funded.result, { Credited: { account: admin } });
deepStrictEqual(funded.state, cells(first.after));
const repeated = fund(fundingRequest(retry), funded.state);
deepStrictEqual(repeated.result, { NonceTooLow: { previous: 1, requested: 1 } });
deepStrictEqual(repeated.state, funded.state);

const failure = await score(1, repeated.state);
deepStrictEqual(failure.result, { InsufficientBalance: { required: 10021, available: 9021 } });
const consumed = { ...funded.state, accounts: accountsFromWire(failure.accounts), blocks: failure.blocks };
deepStrictEqual(consumed, cells(topUp.before));
deepStrictEqual((await score(1, consumed)).result, { NonceTooLow: { previous: 1, requested: 1 } });

const toppedUp = fund(fundingRequest(topUp), consumed);
deepStrictEqual(toppedUp.state, cells(topUp.after));
const published = await score(2, toppedUp.state);
ok("Stored" in published.result);
deepStrictEqual(published.blocks, cells(reference.after_publication).blocks);
const account = reference.after_publication.account;
ok(account);
const publishedAccounts = accountsFromWire(published.accounts);
deepStrictEqual(publishedAccounts, cells(reference.after_publication).accounts);

const projection = submissionAccounts(publishedAccounts);
deepStrictEqual(projection, { ACCOUNT_NONCES: { $map: [[admin, account.nonce]] } });
const fixtures = join(workspace, "kink/submit/cases");
const [submission, live, tips] = await Promise.all(["http-new-output.json", "http-fresh-live.json", "http-fresh-tips.json"]
  .map((name) => Bun.file(join(fixtures, name)).json()));
const admitted = run("submit", {
  PGM: submission, ADMIN: admin, SIGNERS: [admin], LIVE: live, TIPS: tips, BLOCKS: published.blocks, ...projection,
});
strictEqual(admitted.outcome, "accepted");
deepStrictEqual(admitted.account_nonces, [[admin, 3]]);
deepStrictEqual(admitted.blocks, [...published.blocks, { Submitted: { digest: submission.Submit.digest } }]);
console.log(JSON.stringify({
  publication: "exact-score-account-handoff", submission: "existing-adapted-fixture",
  balance: account.balance, adminNonce: toppedUp.state.admin_nonce, height: published.blocks.length,
  accountNonceBeforeSubmission: account.nonce, accountNonceAfterSubmission: 3,
}));
