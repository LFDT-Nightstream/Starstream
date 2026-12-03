import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../../run";

type AbiCall = {
  callee: { AbiMethod: { name: string } };
  receiver: { ValueArgument: { ty: { Abi: { declaration: { Declared: {
    module: string;
    name: string;
  } } } } } };
};

function methodCalls(term: unknown): AbiCall[] {
  if (!term || typeof term !== "object") return [];
  return Object.entries(term).flatMap(([constructor, payload]) =>
    constructor === "MethodCall" ? [payload as AbiCall] : methodCalls(payload));
}

function checkedMethods(entry: string) {
  const graph = loadModuleGraph(join(import.meta.dir, "fixtures", `${entry}.star`));
  return methodCalls(elaborateGraph(graph)).map(({ callee, receiver }) => {
    const declaration = receiver.ValueArgument.ty.Abi.declaration.Declared;
    return [callee.AbiMethod.name, declaration.module, declaration.name];
  }).sort(([left], [right]) => left.localeCompare(right));
}

for (const entry of ["named", "namespace"]) {
  assert.deepEqual(checkedMethods(entry), [["get", "provider.star", "Capability"]], entry);
}
assert.deepEqual(checkedMethods("collision"), [
  ["get", "provider.star", "Capability"],
  ["local_read", "collision.star", "Capability"],
]);
