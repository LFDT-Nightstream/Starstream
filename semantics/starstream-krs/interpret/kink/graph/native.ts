import assert from "node:assert/strict";
import { resolve } from "node:path";

export const nativePin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";

export async function runPinned(mode: "--graph-run" | "--source-run" | "--cardano-run", variable: string) {
  const binary = Bun.env[variable];
  assert.ok(binary, `Set ${variable} to the frozen-pin runtime observer`);
  const executable = resolve(binary);
  const provenance = await Bun.file(executable + ".provenance.json").json() as {
    native_pin: string;
    oracle_sha256: string;
  };
  assert.equal(provenance.native_pin, nativePin, "native graph observer revision");
  const hash = new Bun.CryptoHasher("sha256").update(await Bun.file(executable).arrayBuffer()).digest("hex");
  assert.equal(hash, provenance.oracle_sha256, "native graph observer executable digest");

  const child = Bun.spawn([executable, mode], {
    stdin: "inherit", stdout: "inherit", stderr: "inherit",
  });
  return child.exited;
}

if (import.meta.main) {
  process.exitCode = await runPinned("--graph-run", "STARSTREAM_PINNED_GRAPH_RUNTIME_ORACLE");
}
