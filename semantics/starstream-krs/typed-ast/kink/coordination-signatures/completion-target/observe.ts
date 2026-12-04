import assert from "node:assert/strict";
import { join, relative } from "node:path";
import { exportsByInput, repository, sourcePath } from "../fixture";
import { defaultOracle, pin, provenance } from "./provenance";

const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "checked");
const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string } };
};
assert.equal(protocol, "kink-implementation/6");
const id = inputs.entry_path.replace(/\.star$/, "") as keyof typeof exportsByInput;
assert.ok(Object.hasOwn(exportsByInput, id));
const fixture = relative(repository, sourcePath(id));
const original = Bun.spawnSync(["git", "-C", repository, "show", `${pin}:${fixture}`]);
assert.equal(original.exitCode, 0, original.stderr.toString());
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), original.stdout, fixture);

const oracle = Bun.env.STARSTREAM_COMPLETION_SCRIPT_VALUE_ORACLE ?? defaultOracle;
if (mode === "native") {
  const record = await Bun.file(oracle + ".provenance.json").json();
  assert.deepEqual(record, await provenance(oracle), "Signature observer must come from the pinned build");
}
const run = Bun.spawn([process.execPath, join(import.meta.dir, "../observe.ts"), mode], {
  stdin: Buffer.from(request), stdout: "inherit", stderr: "inherit",
  env: { ...Bun.env, STARSTREAM_SCRIPT_VALUE_ORACLE: oracle },
});
process.exitCode = await run.exited;
