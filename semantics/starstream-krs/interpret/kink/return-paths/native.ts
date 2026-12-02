import { join } from "node:path";
import { observeCoreI64 } from "../core-i64-oracle";
import { entry, pinnedFixture } from "./fixture";

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport?: { name: string; arguments: number[] } }[] };
};
const { source, cases } = await pinnedFixture();
if (source !== await Bun.file(join(import.meta.dir, "generated", entry)).text()) {
  throw new Error("Checked fixture bytes differ from the pinned return-path source");
}
const [invocation, ...rest] = request.inputs.invocations;
const target = invocation?.CallExport;
if (request.protocol !== "kink-implementation/6" || request.inputs.entry !== entry || rest.length ||
    !target || target.arguments.length !== 1 ||
    !cases.some(({ name, argument }) => name === target.name && argument === target.arguments[0])) {
  throw new Error("Expected one exact invocation from the pinned return-path test");
}
await Bun.write(Bun.stdout, observeCoreI64(request.protocol, source, target.name, target.arguments));
