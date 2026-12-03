import { isDeepStrictEqual } from "node:util";
import { join } from "node:path";
import { emitComponent } from "../../build";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { entry, files, workspace } from "./fixtures";

const [emitter, registry] = Bun.argv.slice(2);
if ((emitter !== "native" && emitter !== "krs") || (registry !== "complete" && registry !== "empty")) {
  throw new Error("Expected an emitter and a dependency registry mode");
}
type Invocation = { CallExport: { name: string; arguments: unknown[] } };
const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { program: unknown; entry: string; invocations: Invocation[] };
};
if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
const target = request.inputs.invocations[0]?.CallExport;
if (request.inputs.entry !== entry || target?.name !== "run" || request.inputs.invocations.length !== 1) {
  throw new Error("Expected the upstream cross-contract entry and run export");
}

const omitDependencies = registry === "empty";
const inputs = {
  actions: [{ CallScript: target }, "RunTests"],
  observe_linkage: true,
  omit_dependencies: omitDependencies,
};
const bytes = (artifact: ArrayBuffer) => ({ $hex: Buffer.from(artifact).toString("hex") });
let payload: unknown;
if (emitter === "native") {
  const bundle = { entry, files: await Promise.all(files.map(async (file) => [file, await Bun.file(join(workspace, file)).text()])) };
  payload = { ...inputs, workspace: true, source: { $hex: Buffer.from(JSON.stringify(bundle)).toString("hex") } };
} else {
  const artifact = await emitComponent(request.inputs.program, true, entry);
  const core = await WebAssembly.compile(artifact.coreModule);
  if (WebAssembly.Module.customSections(core, "component-type").length !== 1) {
    throw new Error("Expected one component interface section in the core module");
  }
  payload = { ...inputs, component: bytes(artifact.component), dependencies: artifact.dependencies.map(({ component }) => bytes(component)) };
}
const mode = emitter === "native" ? "--graph-run" : "--component-run";
const oracle = Bun.spawnSync([join(packageDirectory, "target/debug/starstream-native-oracle"), mode], {
  stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs: payload })),
  stdout: "pipe",
  stderr: "pipe",
});
if (oracle.exitCode !== 0) throw new Error(oracle.stderr.toString());
const answer = JSON.parse(oracle.stdout.toString());
const expected = omitDependencies
  ? { outcome: "unlinked", observations: ["link:helper:()->(S64):false"] }
  : { outcome: "completed", observations: ["link:helper:()->(S64):true", "script:run:i64:9", "test:starstream:test::unit"] };
if (answer.end !== "final" || !isDeepStrictEqual(answer.cells, expected)) {
  throw new Error(`Unexpected ${emitter} link observation ${JSON.stringify(answer)}`);
}
console.log(JSON.stringify(answer));
