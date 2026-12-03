import { join } from "node:path";
import { observeCoreI64 } from "../core-i64-oracle";
import { pinnedFixtures } from "./fixture";

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport?: { name: string; arguments: number[] } }[] };
};
const fixture = (await pinnedFixtures()).find(({ entry }) => entry === request.inputs.entry);
const [invocation, ...rest] = request.inputs.invocations;
const target = invocation?.CallExport;
const original = fixture?.cases.find(({ name }) => name === target?.name);
if (request.protocol !== "kink-implementation/6" || rest.length || !target || target.arguments.length ||
    !fixture || !original || fixture.source !== await Bun.file(join(import.meta.dir, "generated", fixture.entry)).text()) {
  throw new Error("Expected an exact source and invocation from the pinned let-pattern tests");
}
await Bun.write(Bun.stdout, observeCoreI64(request.protocol, fixture.source, original.wasmExport, []));
