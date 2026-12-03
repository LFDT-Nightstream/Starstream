import { parseExactJson } from "../../../krs-run";
import { invokeComponent, withEmittedComponent } from "../wasmtime";

const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { program: unknown; entry: string; invocations: { CallExport: { name: string; arguments: unknown[] } }[] };
};
if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
const { program, entry, invocations } = request.inputs;
const target = invocations[0]?.CallExport;
if (!target || invocations.length !== 1) throw new Error("Expected one fixture export invocation");
const cells = await withEmittedComponent(program, true, entry, (component) => {
  const result = invokeComponent(component, target.name, target.arguments);
  if (result.outcome === "trap") throw new Error(`Emitted export ${target.name} trapped`);
  if (!/^-?\d+$/.test(result.value)) throw new Error(`Expected one i64 result, got ${result.value}`);
  return {
    outcome: "completed",
    reason: "",
    guest_outcome: { Returned: { ty: "I64", value: parseExactJson(result.value), resources: {} } },
  };
});
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
