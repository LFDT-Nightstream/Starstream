import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { checkHistory, readFromNative, readResult, reference, type Bytes, type Component, type Reference, type TransactionInput } from "./native";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: {
    request: { GetRpcInterface: { reference: Reference } };
    contracts: [Bytes, Component][];
    transactions: [Bytes, TransactionInput][];
  };
};
strictEqual(protocol, "kink-implementation/6");
const requested = inputs.request.GetRpcInterface.reference;
const [[contractDigest, contract]] = inputs.contracts;
strictEqual(inputs.contracts.length, 1);
const original = inputs.transactions.find(([digest]) => digest.$hex === requested.Transaction.digest.$hex);
ok(original);
const output = original[1].Contents.outputs[0]?.Snapshot;
ok(output);
const spend = inputs.transactions.length === 2;
const observed = readFromNative(
  contract.Contract.component.$hex, output.contract.$hex, output.instance, requested.Transaction.index, spend,
);
strictEqual(contractDigest.$hex, new Bun.CryptoHasher("sha256").update(Buffer.from(contract.Contract.component.$hex, "hex")).digest("hex"));
deepStrictEqual(requested, reference(observed));
checkHistory(inputs.transactions, observed);
console.log(JSON.stringify(await readResult(observed)));
