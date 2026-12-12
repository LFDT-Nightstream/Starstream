import { expect, test } from "bun:test";
import { LedgerSession, runLedgerDefinition } from "./session";
import admin from "./kink/submit/cases/admin-key.json";
import score from "./kink/publication/cases/score-nonce-1.json";

const digest = (byte: string) => ({ $hex: byte.repeat(32) });
const output = (instance = "meter", input: unknown = "New") => ({ Snapshot: {
  contract: digest("aa"), instance, input, storage: { $hex: "2a" }, methods: [], modules: [],
} });

test("late refusal preserves both tips, history and nonce for the next attempt", () => {
  const ledger = new LedgerSession([output(), output()]);
  const genesis = (index: number) => ({ Genesis: { index } });
  const tx = (byte: string, index: number) => ({ Transaction: { digest: digest(byte), index } });
  const first = ledger.submit({
    inputs: [genesis(1)], outputs: [output("meter", { Continued: { index: 0 } })], events: [],
  }, digest("bb"), 1);
  expect(first.class).toBe("finished");

  const before = ledger.state;
  const request = {
    inputs: [tx("bb", 0), genesis(0)],
    outputs: [output("meter", { Continued: { index: 1 } }), output("wrong", { Continued: { index: 0 } })],
    events: [],
  };
  const bad = ledger.submit(request, digest("cc"), 2);
  expect(bad.class).toBe("refused");
  expect(bad.cells.reason).toBe("output-coroutine-mismatch");
  expect(ledger.state).toEqual(before);
  expect(ledger.read({ GetTransaction: { digest: digest("cc") } }).class).toBe("refused");

  request.outputs[1] = output("meter", { Continued: { index: 0 } });
  const good = ledger.submit(request, digest("dd"), 2);
  expect(good.class).toBe("finished");
  expect(ledger.state.account_nonces).toEqual([[ledger.admin, 2]]);
  expect(ledger.state.blocks).toEqual([...before.blocks, { Submitted: { digest: digest("dd") } }]);
  expect(ledger.state.tips).toContainEqual([genesis(0), tx("dd", 0)]);
  expect(ledger.state.tips).toContainEqual([genesis(1), tx("dd", 1)]);
  expect(ledger.state.live.map(([key]) => key)).toHaveLength(2);
  expect(ledger.read({ GetInput: { reference: tx("bb", 0) } }).class).toBe("finished");
  expect(ledger.read({ GetRpcInterface: { reference: tx("bb", 0) } }).cells.result)
    .toEqual({ Rejected: { reason: "utxo-not-found" } });
}, 120_000);

// Mirrors malformed_publication_preserves_nonce_but_insufficient_funds_consumes_it
// in the native oracle, passing model outputs across both facet boundaries.
test("publication consumes a nonce on a fee refusal, then requires a fresh nonce after funding", () => {
  let accounts: unknown = [];
  let blocks: unknown = [];
  let contracts: unknown = [];
  let adminNonce: unknown = 0;
  const fund = (nonce: number, amount: number) => {
    const end = runLedgerDefinition("funding", {
      PGM: { Fund: { account: admin, nonce, amount } },
      ADMIN: admin, SIGNERS: [admin], ADMIN_NONCE: adminNonce, ACCOUNTS: accounts, BLOCKS: blocks,
    });
    expect(end.class).toBe("finished");
    ({ accounts, blocks, admin_nonce: adminNonce } = end.cells);
    expect(adminNonce).toEqual(nonce);
  };
  const publish = (nonce: number, reason?: string) => {
    const end = runLedgerDefinition("publication", {
      PGM: { Publish: { ...score.Publish, nonce } },
      PUBLISHER: admin, CONTRACTS: contracts, ACCOUNTS: accounts, BLOCKS: blocks,
    });
    expect(end.class).toBe(reason ? "refused" : "finished");
    if (reason) {
      expect(end.reason).toBe(reason);
      expect(end.cells.blocks).toEqual(blocks);
      expect(end.cells.contracts).toEqual({});
    }
    ({ accounts, blocks, contracts } = end.cells);
  };
  const account = (nonce: number, balance: number) => [[admin, { Balance: { nonce, balance } }]];
  fund(1, 9021);
  publish(-1, "invalid-input");
  expect(accounts).toEqual(account(0, 9021));
  publish(1, "insufficient-balance");
  expect(accounts).toEqual(account(1, 9021));
  fund(2, 1000);
  publish(1, "nonce-too-low");
  expect(accounts).toEqual(account(1, 10021));
  publish(2);
  expect(accounts).toEqual(account(2, 0));
  const { digest, component, rpc } = score.Publish;
  expect(contracts).toEqual([[digest, { Contract: { component, interfaces: rpc.Derived.instances } }]]);
  expect(blocks).toEqual([
    { Funded: { account: admin, nonce: 1, amount: 9021 } },
    { Funded: { account: admin, nonce: 2, amount: 1000 } },
    { Published: { digest } },
  ]);
}, 120_000);
