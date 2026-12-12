import { bindStatement } from "./counter-statement";
import { scheduleCommitment } from "../../../../starstream-interleaving-krs/schedule-commitment";
import { expect, test } from "bun:test";
import { bindCounters, fixture, scheduleCounters } from "./counter-handoff";
import { guestOutcome, guestTrace } from "./guest-transaction";
import { captureGuest, ledgerMethodWords, prepareGuest } from "./observe-krs-transaction";
import { captureNativeTransaction } from "./observe-native-transaction";
import { LedgerSession } from "../../../../starstream-ledger-krs/session";
import { replayScheduled } from "../../../../starstream-interleaving-krs/replay";
import { finalizeScheduled } from "../../../../starstream-interleaving-krs/finalize";

for (const [name, survivor] of [["continue-a", 0], ["continue-b", 1], ["fresh", 2]] as const) {
  test(name + " preserves output lineage through replay and ledger history", async () => {
    const inputs = fixture(name === "fresh" ? "continue-a" : name);
    if (name === "fresh") {
      const source = Buffer.from(inputs.source.$hex, "hex").toString();
      inputs.source = { $hex: Buffer.from(source.replace("a.add(last);",
        "a.retire();\n        let fresh = Counter::new(last);")).toString("hex") };
    }
    const request = new TextEncoder().encode(JSON.stringify({ protocol: "kink-implementation/6", inputs }));
    const native = captureNativeTransaction(request.buffer).cells;
    const prepared = await prepareGuest(inputs);
    if (prepared.kind !== "ready") throw new Error(prepared.kind);
    if (name === "continue-b") {
      const corrupt = structuredClone(prepared.snapshots);
      corrupt[1].Snapshot.point = 999;
      const failed = prepared.invoke(corrupt);
      expect(guestOutcome(failed)).toEqual({ Refused: { reason: "unknown-suspension-point" } });
      expect(guestTrace(failed).instance_events.some(event => "Enter" in event || "Write" in event)).toBe(false);
    }
    const guest = prepared.execute();
    if (guest.kind !== "returned") throw new Error(guest.kind);
    const scheduled = scheduleCounters(guest, native);
    expect(scheduled.statement.outputs.map((x: { utxo: number }) => x.utxo)).toEqual([survivor]);

    // Keep event names and ordering fixed while changing one association or payload.
    const events = guest.trace.instance_events;
    const call = events.find(event => "Call" in event && "Utxo" in event.Call.callee);
    if (!call || !("Call" in call) || !("Utxo" in call.Call.callee)) throw new Error("Missing counter call");
    const changed = (callee: typeof call.Call.callee, args: unknown[]) => ({
      ...guest, trace: { ...guest.trace, instance_events: events.map(event =>
        event === call ? { Call: { ...call.Call, callee, arguments: args } } : event) },
    });
    expect(() => bindCounters(changed({ Utxo: { id: 3 - call.Call.callee.Utxo.id } }, call.Call.arguments), native))
      .toThrow("per-instance trace mismatch");
    expect(() => bindCounters(changed(call.Call.callee, [99]), native)).toThrow("per-instance trace mismatch");

    if (name === "continue-a" && native.trace.outcome === "captured") {
      const statement = scheduled.statement;
      const outputs = statement.outputs.map(output => ({ ...output, storage: statement.inputs[1].storage }));
      const changedRoot = { ...native, trace: { ...native.trace, statement: { ...statement, outputs } } };
      expect(() => bindCounters(guest, changedRoot)).toThrow("Counter storage commitment mismatch");
    }
    const execution = replayScheduled(scheduled);
    if (execution.outcome !== "replayed") throw new Error("Disabled at " + execution.index);
    expect(finalizeScheduled(scheduled, execution)).toEqual({
      outcome: "complete", outputs: 1, coordinator_cursor: scheduled.coordinators.length + 1,
    });

    const digestWords = scheduleCommitment(scheduled);
    expect(digestWords).toHaveLength(4);
    const swapped = [...scheduled.utxos].reverse();
    expect(JSON.stringify(scheduleCommitment({ ...scheduled, utxos: swapped }))).not.toBe(JSON.stringify(digestWords));

    // The ledger model takes authenticated transaction digests and nonces
    // from its host. These test labels are distinct from trace commitments.
    const ledger = new LedgerSession(guest.stock);
    const digest = { $hex: "31".repeat(32) };
    const reference = { Transaction: { digest, index: 0 } };
    const statement = scheduled.statement;
    const wrong = bindStatement(guest, scheduled, {
      ...statement, entry: { ...statement.entry, resource_ids: [5, 1, 0, 0] },
    });
    expect(wrong.class).toBe("refused");
    expect(wrong.cells.result).toEqual({ Rejected: { reason: "invalid-statement-entry" } });
    if (name === "fresh") {
      expect(guest.transaction.outputs[0].Snapshot.input).toBe("New");
      const alias = bindStatement(guest, scheduled, {
        ...statement, outputs: statement.outputs.map(output => ({ ...output, utxo: 0 })),
      });
      expect(alias.class).toBe("refused");
    }
    const binding = bindStatement(guest, scheduled);
    expect(binding.class).toBe("finished");
    const { Bound } = binding.cells.result as { Bound: { transaction: { Contents: typeof guest.transaction } } };
    const first = ledger.submit(Bound.transaction.Contents, digest, 1);
    expect(first.class).toBe("finished");
    const published = ledger.read({ GetTransaction: { digest } });
    expect(published.class).toBe("finished");
    const record = published.cells.result as { Published: { transaction: { Contents: typeof guest.transaction } } };
    const contents = record.Published.transaction.Contents;
    expect(contents.inputs).toEqual(guest.transaction.inputs);
    expect(contents.events).toEqual(guest.transaction.events);
    expect(JSON.stringify(contents.outputs)).toBe(JSON.stringify(guest.transaction.outputs));
    expect(ledger.state.tips).toContainEqual([name === "fresh" ? reference : { Genesis: { index: survivor } }, reference]);
    const historical = () => ledger.read({ GetInput: { reference } }).cells.result;
    const before = historical();
    expect(JSON.stringify(before)).toBe(JSON.stringify({ Output: { output: guest.transaction.outputs[0] } }));
    const spend = ledger.submit({ inputs: [reference], outputs: [], events: [] }, { $hex: "32".repeat(32) }, 2);
    expect(spend.class).toBe("finished");
    expect(ledger.state.live).toEqual([]);
    expect(ledger.read({ GetRpcInterface: { reference } }).cells.result).toEqual({ Rejected: { reason: "utxo-not-found" } });
    expect(JSON.stringify(historical())).toBe(JSON.stringify(before));
  }, 480_000);
}

test("two ledger assertions survive replay as one required signer and prevent publication", async () => {
  const inputs = fixture("continue-a");
  const source = Buffer.from(inputs.source.$hex, "hex").toString()
    .replace("contract;", "contract;\nimport { PublicKey, assert_transaction_signed_by } from starstream:std/ledger;")
    .replace("let first =", "runtime assert_transaction_signed_by(PublicKey { dummy: 17 });\n    ".repeat(2) + "let first =");
  inputs.source = { $hex: Buffer.from(source).toString("hex") };
  const request = new TextEncoder().encode(JSON.stringify({ protocol: "kink-implementation/6", inputs }));
  const native = captureNativeTransaction(request.buffer).cells;
  const guest = await captureGuest(inputs, [0, 1].map(id => ({ Result: { id, value: "Unit" } })));
  if (guest.kind !== "returned") throw new Error(guest.kind);
  const scheduled = scheduleCounters(guest, native);
  expect(scheduled.instances[0].filter(step => step.event === "assert_signed_by")).toHaveLength(2);
  expect(scheduled.required_signers).toEqual([17n]);
  expect(guest.transaction.required_signers).toEqual([17]);
  const replay = replayScheduled(scheduled);
  if (replay.outcome !== "replayed") throw new Error("Disabled at " + replay.index);
  expect(finalizeScheduled(scheduled, replay).outcome).toBe("complete");
  const missing = bindStatement(guest, scheduled, { ...scheduled.statement, signers: [] });
  expect(missing.cells.result).toEqual({ Rejected: { reason: "statement-signer-mismatch" } });
  const binding = bindStatement(guest, scheduled);
  expect(binding.class).toBe("finished");
  const { Bound } = binding.cells.result as { Bound: { transaction: { Contents: typeof guest.transaction } } };
  const ledger = new LedgerSession(guest.stock);
  // KRS renders sets as arrays, and large words as strings or raw integers.
  // Normalize only that representation, preserving the rest of each record.
  const state = () => ({
    ...ledger.state,
    live: ledger.state.live.map(([ref, item]) => {
      const { Unspent } = item as { Unspent: { coroutine: unknown; output: typeof guest.stock[number] } };
      const { methods, ...snapshot } = Unspent.output.Snapshot;
      return [ref, Unspent.coroutine, snapshot, JSON.stringify(ledgerMethodWords(methods))];
    }),
  });
  const before = state();
  const submission = ledger.submit(Bound.transaction.Contents, { $hex: "33".repeat(32) }, 1);
  expect(submission.class).toBe("refused");
  expect(submission.cells.reason).toBe("input-unauthorized");
  expect(state()).toEqual(before);
}, 480_000);

test("two survivors keep separate output roots, tips and spendability", async () => {
  const inputs = fixture("continue-a");
  const source = Buffer.from(inputs.source.$hex, "hex").toString().replace("b.retire();", "b.add(last);");
  inputs.source = { $hex: Buffer.from(source).toString("hex") };
  const request = new TextEncoder().encode(JSON.stringify({ protocol: "kink-implementation/6", inputs }));
  const native = captureNativeTransaction(request.buffer).cells;
  const guest = await captureGuest(inputs);
  if (guest.kind !== "returned") throw new Error(guest.kind);
  const scheduled = scheduleCounters(guest, native);
  const execution = replayScheduled(scheduled);
  if (execution.outcome !== "replayed") throw new Error("Disabled at " + execution.index);
  expect(finalizeScheduled(scheduled, execution)).toEqual({
    outcome: "complete", outputs: 2, coordinator_cursor: scheduled.coordinators.length + 1,
  });
  expect(scheduleCommitment(scheduled)).toHaveLength(4);
  const statement = scheduled.statement;
  expect(statement.outputs.map((item: { utxo: number }) => item.utxo)).toEqual([0, 1]);
  const swapped = bindStatement(guest, scheduled, { ...statement, outputs: [...statement.outputs].reverse() });
  expect(swapped.class).toBe("refused");
  const binding = bindStatement(guest, scheduled);
  expect(binding.class).toBe("finished");
  const { Bound } = binding.cells.result as { Bound: { transaction: { Contents: typeof guest.transaction } } };
  const ledger = new LedgerSession(guest.stock);
  const digest = { $hex: "34".repeat(32) };
  expect(ledger.submit(Bound.transaction.Contents, digest, 1).class).toBe("finished");
  const refs = [0, 1].map(index => ({ Transaction: { digest, index } }));
  refs.forEach((ref, index) => expect(ledger.state.tips).toContainEqual([{ Genesis: { index } }, ref]));
  expect(ledger.submit({ inputs: [refs[0]], outputs: [], events: [] }, { $hex: "35".repeat(32) }, 2).class).toBe("finished");
  expect(ledger.state.tips).toEqual([[{ Genesis: { index: 1 } }, refs[1]]]);
  expect(ledger.state.live.map(([reference]) => reference)).toEqual([refs[1]]);
}, 480_000);
