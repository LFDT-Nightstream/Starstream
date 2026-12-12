import { expect, test } from "bun:test";
import { join } from "node:path";
import { parseExactJson } from "../../krs-run";
import { nativeSource, programDigest, type Program } from "./native-source";
import bindings from "./native-sources.json";

test("every recorded artifact and its source still match the selected pair", async () => {
  for (const [path, binding] of Object.entries(bindings)) {
    const program = parseExactJson(await Bun.file(join(import.meta.dir, path)).text()) as Program;
    expect(programDigest(program)).toBe(binding.program);
    expect(await nativeSource(program, program.Modules.entries[0])).toBeTruthy();
  }
});

test("adjacent u64 values remain distinct in program identity", () => {
  expect(programDigest(parseExactJson("18446744073709551614"))).not.toBe(programDigest(parseExactJson("18446744073709551615")));
});
