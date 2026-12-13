import assert from "node:assert/strict";
import { resolve } from "node:path";
import { runDefinition } from "../../../krs-run";
import type { CounterStatement, scheduleCounters } from "./counter-handoff";
import type { captureGuest } from "./observe-krs-transaction";

type Guest = Extract<Awaited<ReturnType<typeof captureGuest>>, { kind: "returned" }>;

function bytes(words: readonly (number | bigint)[]) {
  const buffer = Buffer.alloc(32);
  if (words.length === 4) words.forEach((word, i) => buffer.writeBigUInt64LE(BigInt(word), 8 * i));
  else {
    assert.equal(words.length, 8);
    words.forEach((word, i) => buffer.writeUInt32LE(Number(word), 4 * i));
  }
  return { $hex: buffer.toString("hex") };
}

function method(words: readonly number[]) {
  const data = Buffer.from(bytes(words).$hex, "hex");
  const [first, second, third, fourth] = [0, 8, 16, 24].map(i => ({ $int: data.readBigUInt64LE(i).toString() }));
  return { Hash: { first, second, third, fourth } };
}

// The logical checkpoint and the backend root have different encodings.
// Pair them by input reference or observed survivor after bindCounters checks
// the decoded state. The ledger checks the pair against the public statement.
export function bindStatement(guest: Guest, scheduled: ReturnType<typeof scheduleCounters>,
  statement: CounterStatement = scheduled.statement) {
  const entry = scheduled.instances[0][0];
  assert.ok(entry.event === "enter_call");
  const entry_resources = entry.resources.handles.map((handle: number, lane: number) => {
    const kind = (entry.resources.kinds >> (2 * lane)) & 3;
    if (kind === 0) return 0;
    assert.equal(kind, 1);
    const index = guest.bindings.findIndex(({ Hydrated }) => Hydrated.handle === handle);
    assert.ok(index >= 0);
    return 4 * index + kind;
  });
  const loaded = guest.bindings.map(({ Hydrated: { reference, snapshot } }, index) => {
    const step = scheduled.instances[scheduled.utxos[index]][0];
    assert.equal(step.event, "set_storage");
    return { Input: { reference, snapshot, root: bytes(step.storage) } };
  });
  let nextCreated = loaded.length;
  const stored = guest.transaction.outputs.map(({ Snapshot: { input, instance, storage, contract } }) => {
    // This fixture creates at most one fresh Counter and never consumes it.
    const id = input === "New" ? nextCreated++ : input.Continued.index;
    const step = scheduled.instances[scheduled.utxos[id]].at(-1);
    assert.equal(step.event, "get_storage");
    return { Value: { contract, instance, storage, root: bytes(step.storage) } };
  });
  const request = { Bind: {
    entry_resources, transaction: { Contents: { ...guest.transaction, nonces: { $map: [] } } },
    statement: { Declared: {
      resource_ids: statement.entry.resource_ids,
      script: bytes(statement.entry.script), arguments: bytes(statement.entry.arguments),
      inputs: statement.inputs.map(x => ({ Input: { root: bytes(x.storage), methods: x.methods.map(method) } })),
      outputs: statement.outputs.map(x => ({ Output: { id: x.utxo, root: bytes(x.storage), registrations: x.methods.map(method) } })),
      signers: { $set: statement.signers },
    } },
    loaded, stored,
  } };
  return runDefinition("starstream-ledger-krs", "statement",
    "--manifest-path", resolve(import.meta.dir, "../../../../starstream-ledger-krs/Cargo.toml"),
    "--input", "PGM=" + JSON.stringify(request));
}
