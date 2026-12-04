import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { parseExactJson } from "../../../../krs-run";
import { interpretProgram } from "../../../run";
import { artifactPath, fixtures, pinned, snapshotFile, sourceFile, type Entry } from "./fixture";

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { entry: Entry; program: unknown; invocations: { CallExport: { name: string; arguments: number[] } }[] };
};
assert.equal(protocol, "kink-implementation/6");
assert.ok(Object.hasOwn(fixtures, inputs.entry));
const entry = inputs.entry;
const fixture = fixtures[entry];
const [action, ...others] = inputs.invocations;
assert.deepEqual(others, []);
assert.equal(action?.CallExport.name, fixture.exportName);
const args = action.CallExport.arguments;
assert.ok(fixture.arguments.some(expected => expected.length === args.length && expected.every((value, i) => value === args[i])));

const artifact = artifactPath(entry);
const sourceDigest = new Bun.CryptoHasher("sha256").update(pinned(sourceFile(entry))).digest("hex");
assert.equal((await Bun.file(artifact + ".sha256").text()).trim(), sourceDigest);
assert.deepEqual(inputs.program, parseExactJson(await Bun.file(artifact).text()));

async function observeWasmtime() {
  const snapshot = pinned(snapshotFile(entry)).toString();
  const core = snapshot.split("==== Core WebAssembly ====\n")[1]?.split("\n\n==== WIT ====")[0];
  assert.ok(core);
  const lines = core.trimEnd().split("\n");
  const metadata = '  (@custom "component-type"';
  const componentMetadata = lines.indexOf(metadata);
  assert.ok(componentMetadata > 0 && componentMetadata === lines.lastIndexOf(metadata));
  assert.deepEqual(lines.slice(-2), ["  )", ")"]);
  assert.ok(lines.slice(componentMetadata + 1, -2).every(line => !line.trim() || line.startsWith("    ")),
    "Expected component metadata as the final top-level member");

  // The pinned snapshot renders the metadata as nested component WAT. The core
  // function declarations and instructions precede the custom section.
  const directory = await mkdtemp(join(tmpdir(), "starstream-native-control-flow-"));
  let result;
  try {
    const path = join(directory, "snapshot.wat");
    await Bun.write(path, lines.slice(0, componentMetadata).join("\n") + "\n)\n");
    const executable = Bun.env.STARSTREAM_WASMTIME ?? "wasmtime";
    result = Bun.spawnSync([executable, "run", "-W", "unknown-imports-trap=y", "-W", "fuel=10000",
      "--invoke", fixture.wasmName, path, ...args.map(String)]);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }

  assert.equal(result.stdout.toString().trim(), "", "Expected a Unit export");
  if (result.exitCode !== 0) {
    assert.equal(entry, "error.star");
    assert.match(result.stderr.toString(), /wasm trap: wasm `unreachable` instruction executed/);
    return { outcome: "trap", guest_outcome: { Trapped: { kind: "explicit-error" } } };
  }
  return { outcome: "completed", guest_outcome: { Returned: { ty: "Unit", value: "Unit", resources: {} } } };
}

function observeGuest() {
  const end = interpretProgram(inputs.program, inputs.invocations, entry);
  assert.equal(end.class, "finished", end.reason);
  return { outcome: end.cells.outcome, guest_outcome: end.cells.guest_outcome };
}

const runner = Bun.argv[2];
assert.ok(runner === "guest" || runner === "wasmtime");
const cells = runner === "guest" ? observeGuest() : await observeWasmtime();
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
