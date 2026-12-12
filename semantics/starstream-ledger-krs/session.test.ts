import { expect, test } from "bun:test";
import { LedgerSession } from "./session";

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
