import { bindStatement } from "./counter-statement";
import { scheduleCommitment } from "../../../../starstream-interleaving-krs/schedule-commitment";
import { expect, test } from "bun:test";
import { bindCounters, fixture, scheduleCounters } from "./counter-handoff";
import { captureGuest } from "./observe-krs-transaction";
import { captureNativeTransaction } from "./observe-native-transaction";
import { LedgerSession } from "../../../../starstream-ledger-krs/session";
import { replayScheduled } from "../../../../starstream-interleaving-krs/replay";
import { finalizeScheduled } from "../../../../starstream-interleaving-krs/finalize";

for (const [name, survivor] of [["continue-a", 0], ["continue-b", 1]] as const) {
  test(name + " preserves the selected input through replay and ledger history", async () => {
    const inputs = fixture(name);
    const request = new TextEncoder().encode(JSON.stringify({ protocol: "kink-implementation/6", inputs }));
    const native = captureNativeTransaction(request.buffer).cells;
    const guest = await captureGuest(inputs);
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
    expect(ledger.state.tips).toContainEqual([{ Genesis: { index: survivor } }, reference]);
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
