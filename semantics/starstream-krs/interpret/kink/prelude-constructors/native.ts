import { observeCoreI64 } from "../core-i64-oracle";
import { cases, entry, sourceFile } from "./fixture";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport?: { name: string; arguments: unknown[] } }[] };
};
const [invocation, ...rest] = inputs.invocations;
const target = invocation?.CallExport;
if (protocol !== "kink-implementation/6" || inputs.entry !== entry || rest.length ||
    !target || target.arguments.length !== 0 || !cases.some(({ name }) => name === target.name)) {
  throw new Error("Expected one authored nullary prelude constructor invocation");
}
const source = await Bun.file(sourceFile).text();
await Bun.write(Bun.stdout, observeCoreI64(protocol, source, target.name.replaceAll("_", "-"), []));
