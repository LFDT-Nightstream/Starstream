import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { derivedInterface, type PolicyResult } from "../rpc-interface/component-methods";
import { initialBalance, published, rpcFixture } from "../publication/observe-native";

export type Bytes = { $hex: string };
type Binding = Extract<PolicyResult, { Derived: unknown }>["Derived"]["instances"][number];
export type Component = { Contract: { component: Bytes; interfaces: Binding[] } };
export type Reference = { Transaction: { digest: Bytes; index: number } };
export type Snapshot = {
  Snapshot: { contract: Bytes; instance: string; methods: []; storage: Bytes; modules: []; input: "New"; tokens: [] };
};
export type Transaction = {
  Contents: { inputs: Reference[]; outputs: Snapshot[]; events: []; nonces: { $map: [Bytes, number][] }; required_signers: [] };
};
type CapturedTransaction = { contract: string; digest: string; instance: string; nonces: [string, number][] };
type CapturedSpend = { digest: string; input: { transaction: string; index: number }; nonces: [string, number][] };
export type Lookup = {
  transaction: CapturedTransaction;
  spend: CapturedSpend | null;
  publishNonce: number;
  output: { transaction: string; index: number };
} & (
  { status: 200; wit: string; encoded_wit: string; instance: string } |
  { status: 404; error: string }
);

export function readFromNative(component: string, contract: string, instance: string, index: number, spend = false): Lookup {
  const input = Buffer.from(JSON.stringify({
    component, balance: initialBalance, nonce: 2,
    rpc_instance: instance, rpc_output_contract: contract, rpc_output_index: index, spend_rpc_output: spend,
  }));
  const native = published<{ status: number; digest: string; after: { nonce: number }; rpc: Omit<Lookup, "publishNonce"> }>("--publication-case", input);
  strictEqual(native.status, 201);
  strictEqual(native.digest, rpcFixture.digest);
  strictEqual(native.rpc.transaction.contract, contract);
  strictEqual(native.rpc.transaction.instance, instance);
  strictEqual(native.rpc.output.transaction, native.rpc.transaction.digest);
  strictEqual(native.rpc.output.index, index);
  strictEqual(native.rpc.spend !== null, spend);
  return { ...native.rpc, publishNonce: native.after.nonce } as Lookup;
}

const bytes = (value: string): Bytes => ({ $hex: value });

export function reference(native: Lookup): Reference {
  return { Transaction: { digest: bytes(native.output.transaction), index: native.output.index } };
}

export function transaction(native: Lookup): Transaction {
  const observed = native.transaction;
  return {
    Contents: {
      inputs: [],
      outputs: [{ Snapshot: {
        contract: bytes(observed.contract), instance: observed.instance, methods: [],
        storage: bytes(""), modules: [], input: "New", tokens: [],
      } }],
      events: [], nonces: { $map: observed.nonces.map(([key, value]) => [bytes(key), value]) }, required_signers: [],
    },
  };
}

function bindings(native: Extract<Lookup, { status: 200 }>): Binding[] {
  const decoded = derivedInterface(native.instance, Buffer.from(native.encoded_wit, "hex"));
  ok("Derived" in decoded);
  return decoded.Derived.instances;
}

export async function readResult(native: Lookup) {
  if (native.status === 200) {
    strictEqual(native.wit, await Bun.file(new URL("../publication/cases/rpc_get_utxo_wit.wit.json", import.meta.url)).json());
    const interfaces = bindings(native);
    strictEqual(interfaces.length, 1);
    return { end: "final", cells: { k: { $seq: [] }, result: { RpcInterface: { interface: interfaces[0] } } }, readings: [] };
  }
  strictEqual(native.status, 404);
  let reason: string;
  let end = "crate::read::read_rejected";
  if (native.error === "UTXO not found") {
    reason = "utxo-not-found";
  } else if (native.error === "contract not found") {
    reason = "contract-not-found";
  } else {
    strictEqual(native.error, `UTXO instance \`${native.transaction.instance}\` not found`);
    end = "crate::read::rpc_instance_rejected";
    reason = "utxo-instance-not-found";
  }
  return { end: "rejected", refused: { end, reason }, readings: [] };
}

export type TransactionInput = { Contents: Omit<Transaction["Contents"], "nonces"> & { nonces: [Bytes, number][] } };

export function history(observed: Lookup): [Bytes, Transaction][] {
  const published: [Bytes, Transaction][] = [[bytes(observed.transaction.digest), transaction(observed)]];
  const spend = observed.spend;
  if (spend !== null) {
    published.push([bytes(spend.digest), { Contents: {
      inputs: [{ Transaction: { digest: bytes(spend.input.transaction), index: spend.input.index } }],
      outputs: [], events: [],
      nonces: { $map: spend.nonces.map(([key, value]) => [bytes(key), value]) }, required_signers: [],
    } }]);
  }
  return published;
}

export function checkHistory(input: [Bytes, TransactionInput][], observed: Lookup) {
  const expected = history(observed);
  const normalized = input.map(([digest, { Contents }]): [Bytes, Transaction] => [
    digest, { Contents: { ...Contents, nonces: { $map: Contents.nonces } } },
  ]);
  strictEqual(normalized.length, expected.length);
  for (const [digest, contents] of expected) {
    const entry = normalized.find(([key]) => key.$hex === digest.$hex);
    deepStrictEqual(entry, [digest, contents]);
  }
}
