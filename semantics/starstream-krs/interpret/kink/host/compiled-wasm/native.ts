import { artifact, checkedCaller, exportName, wasmPath } from "./fixture";
import { deepStrictEqual } from "node:assert";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { program: typeof checkedCaller; invocations: { CallExport: { name: string; arguments: number[] } }[] };
};
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
deepStrictEqual(inputs.program, checkedCaller);
const [call] = inputs.invocations;
if (inputs.invocations.length !== 1 || call?.CallExport?.name !== "hash" || call.CallExport.arguments.length !== 1) {
  throw new Error(`Expected one invocation of the checked caller for ${artifact}`);
}
const [argument] = call.CallExport.arguments;
if (!Number.isSafeInteger(argument) || argument < 0) throw new Error("Expected the fixture's small unsigned operand");
const result = Bun.spawnSync(["wasmtime", "run", "--invoke", exportName, wasmPath, String(argument)], {
  stdout: "pipe", stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
const output = result.stdout.toString().trim();
if (!/^-?[0-9]+$/.test(output)) throw new Error(`Expected a Wasmtime integer result for ${exportName}`);
const value = JSON.rawJSON(String(BigInt.asUintN(64, BigInt(output))));
const cells = { outcome: "completed", reason: "", guest_outcome: { Returned: { ty: "U64", value, resources: {} } } };
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
