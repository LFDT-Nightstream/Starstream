import { expect, test } from "bun:test";
import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import {
  parseInterleaverJson, projectInstanceObservations, runInterleaver,
  type Declaration, type InstanceEvent, type ReplayEncoding,
} from "../handoffs/interleave";
import { runLedger } from "../handoffs/ledger-client";

const declaration = (kind: string, name: string): Declaration => ({
  Declared: { module: "main.star", kind, name },
});
const spend = declaration("Coordinator", "spend");
const resource = declaration("Utxo", "PayToPublicKey");
const consume = declaration("Method", "PayToPublicKey::consume");
const coordinator = { Coordinator: { id: 0, declaration: spend } };
const utxo = { Utxo: { id: 19 } };
const signer: Extract<InstanceEvent, { HostRequested: unknown }>["HostRequested"]["request"]["Call"]["function"] = {
  Wit: { namespace: "starstream", package: "std", interface: "ledger", name: "assert-transaction-signed-by" },
};
const identity = (index: number): ReturnType<ReplayEncoding["target"]> => [index, 0, 0, 0, 0, 0, 0, 0];
const unit = [0, 0, 0, 0] as const;
const encoding: ReplayEncoding = {
  target: (target) => identity(target === spend ? 1 : 2),
  capability: () => identity(2),
  arguments: () => unit,
  result: () => unit,
  storage: () => [17, 0, 0, 0],
};

function request(id: number, value: unknown): Extract<InstanceEvent, { HostRequested: unknown }> {
  return { HostRequested: { process: utxo, request: {
    Call: { id, function: signer, arguments: [{ Record: { fields: [value] } }], result: "Unit" },
  } } };
}

function reply(id: number, process = utxo): InstanceEvent {
  return { HostReplied: { process, reply: { Result: { id, value: "Unit" } } } };
}

// Isolated checked-observation fixture. The native snapshot and the KRS source run
// have their own inputs and do not stand in for this projection test.
function spendEvents(assertions: readonly InstanceEvent[]): InstanceEvent[] {
  return [
    { Load: { handle: 19, resource, storage: { recipient: { Record: { fields: [17] } } },
      methods: { Method: { name: "consume", rest: "End" } } } },
    { Enter: { process: coordinator, target: spend, arguments: [] } },
    { Call: { caller: coordinator, callee: utxo, target: consume, arguments: [] } },
    { Enter: { process: utxo, target: consume, arguments: [] } },
    ...assertions,
    { Retire: { handle: 19 } },
    { Return: { process: utxo, ty: "Unit", value: "Unit" } },
    { Receive: { caller: coordinator, callee: utxo, ty: "Unit", value: "Unit" } },
    { Return: { process: coordinator, ty: "Unit", value: "Unit" } },
  ];
}

const nativeOracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");

async function assembledSignerKeys(keys: bigint[]) {
  const path = join(packageDirectory, "../starstream-ledger-krs/kink/client/cases/required-signer.toml");
  const { inputs } = Bun.TOML.parse(await Bun.file(path).text()) as { inputs: { PGM: unknown } };
  // The standalone fixture supplies its assembly input and output lineage.
  // The required signer argument is taken from the projected host calls.
  const result = runLedger(inputs.PGM, { requiredSigners: keys });
  expect(result.class).toBe("finished");
  const transaction = (result.cells.result as { Assembled: { required_signers: unknown[]; outputs: unknown[] } }).Assembled;
  expect(transaction.outputs).toEqual([]);
  const exact = parseInterleaverJson(JSON.stringify(transaction.required_signers)) as (number | bigint | string)[];
  return new Set(exact.map((key) => BigInt(key)));
}

test("a resource-local signer assertion feeds ledger assembly and the interleaved statement", async () => {
  const witness = await Bun.file(new URL(
    "./snapshots/native-signer-collection-and-replay/proving/required-signers-binding.json", import.meta.url,
  )).json() as { cells: { required_signers: number[]; statement_signers: number[]; asserted_signers: number[] } };
  const projected = projectInstanceObservations(spendEvents([request(0, 17), reply(0)]), encoding);
  if (!("instances" in projected)) throw new Error(projected.unavailable);
  const [root, input] = projected.instances;
  expect(root.some((step) => step.event === "assert_signed_by")).toBe(false);
  expect(input.filter((step) => step.event === "assert_signed_by").map(({ key }) => Number(key)))
    .toEqual(witness.cells.asserted_signers);
  expect(input.map(({ event }) => event)).toEqual([
    "set_storage", "enter_call", "assert_signed_by", "yield_begin", "return",
  ]);
  const interleaved = runInterleaver(nativeOracle, projected, true);
  expect(interleaved.statement.signers).toEqual(witness.cells.statement_signers);
  expect(interleaved.replay.outcome).toBe("verified");
  expect(await assembledSignerKeys(projected.required_signers)).toEqual(new Set(witness.cells.required_signers.map(BigInt)));
}, 60_000);

test("multiple assertions retain execution order and deduplicate exact u64 keys for assembly", async () => {
  const i64 = 9007199254740993n;
  const high = 18446744073709551615n;
  const raw = parseExactJson(i64.toString());
  const tagged = { $int: high.toString() };
  const projected = projectInstanceObservations(spendEvents([
    request(0, tagged), reply(0), request(1, raw), reply(1), request(2, 17), reply(2), request(3, tagged), reply(3),
  ]), encoding);
  if (!("instances" in projected)) throw new Error(projected.unavailable);
  expect(projected.instances[1].filter((step) => step.event === "assert_signed_by").map(({ key }) => key))
    .toEqual([high, i64, 17n, high]);
  expect(projected.required_signers).toEqual([17n, i64, high]);
  const interleaved = runInterleaver(nativeOracle, projected, false);
  expect(interleaved.statement.signers).toEqual([17, i64, high]);
  expect(await assembledSignerKeys(projected.required_signers)).toEqual(new Set([17n, i64, high]));
}, 60_000);

test("a request needs a matching unit reply from its process", () => {
  expect(() => projectInstanceObservations(spendEvents([request(0, 17)]), encoding))
    .toThrow("Missing reply");
  expect(() => projectInstanceObservations(spendEvents([
    request(0, 17), { HostReplied: { process: coordinator, reply: { Result: { id: 0, value: "Unit" } } } },
  ]), encoding)).toThrow("successful unit reply from its process");
  expect(() => projectInstanceObservations(spendEvents([
    request(0, 17), { HostReplied: { process: utxo, reply: { Failed: { id: 0, reason: "rejected" } } } },
  ]), encoding)).toThrow("successful unit reply");
  expect(() => projectInstanceObservations(spendEvents([request(0, 17), reply(0), reply(0)]), encoding))
    .toThrow("Repeated reply");
  expect(() => projectInstanceObservations(spendEvents([reply(0), request(0, 17)]), encoding))
    .toThrow("Reply before host request");
});

test("ledger signer arguments are exact single-field u64 records", () => {
  for (const value of [-1n, 18446744073709551616n, Number.MAX_SAFE_INTEGER + 1, "17"]) {
    expect(() => projectInstanceObservations(spendEvents([request(0, value), reply(0)]), encoding))
      .toThrow("exact u64 signer key");
  }
  const malformed = request(0, 17);
  malformed.HostRequested.request.Call.arguments = [{ Record: { fields: [17, 18] } }];
  expect(() => projectInstanceObservations(spendEvents([malformed, reply(0)]), encoding))
    .toThrow("one field");
});

test("an unrelated host call and a trapped execution produce no signer authority", () => {
  const other = request(0, 17);
  other.HostRequested.request.Call.function = { Wit: { ...signer.Wit, interface: "cardano" } };
  const unrelated = projectInstanceObservations(spendEvents([other, reply(0)]), encoding);
  expect(unrelated).toEqual({ unavailable: "guest host request outside the replay slice", required_signers: [] });
  const trapped = spendEvents([request(0, 17), reply(0)]);
  trapped.push({ Trap: { process: coordinator, kind: "explicit-error" } });
  expect(projectInstanceObservations(trapped, encoding)).toEqual({ unavailable: "guest trapped", required_signers: [] });
});
