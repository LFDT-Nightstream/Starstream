#!/usr/bin/env bun
import assert from "node:assert/strict";
import { basename, dirname, join } from "node:path";

const { STARSTREAM_MINT_QUINT, STARSTREAM_MINT_ITF } = Bun.env;
assert.ok(STARSTREAM_MINT_QUINT && STARSTREAM_MINT_ITF);
const args = Bun.argv.slice(2);
const result = Bun.spawnSync([STARSTREAM_MINT_QUINT, ...args], { stdout: "inherit", stderr: "inherit" });
if (!result.success) process.exit(result.exitCode ?? 1);
if (args[0] === "test") {
  const output = args.find(arg => arg.startsWith("--out-itf="))?.slice("--out-itf=".length);
  assert.ok(output);
  const directory = dirname(output);
  const pattern = basename(output).replaceAll("{test}", "*").replaceAll("{seq}", "*");
  const files = [...new Bun.Glob(pattern).scanSync({ cwd: directory })];
  assert.equal(files.length, 1);
  await Bun.write(STARSTREAM_MINT_ITF, Bun.file(join(directory, files[0])));
}
