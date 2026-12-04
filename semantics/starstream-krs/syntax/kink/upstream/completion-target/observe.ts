import assert from "node:assert/strict";
import { join } from "node:path";

type Source = { source_sha256: string };
const [mode, scope] = Bun.argv.slice(2);
assert.ok(scope === undefined || scope === "conditional-else");
const inventory = scope === "conditional-else"
  ? "../../nested-expressions/conditional-else/PROVENANCE.toml"
  : "SOURCES.toml";
const pins = Bun.TOML.parse(await Bun.file(join(import.meta.dir, inventory)).text()) as
  { starstream: string; case: Source[] } | { starstream: string; program: Source[] };
const oracle = Bun.env.STARSTREAM_TARGET_PARSER_ORACLE ?? join(import.meta.dir, ".native-parser");
const receipt = await Bun.file(oracle + ".provenance.json").json() as { nativePin: string; observerSha256: string };
assert.equal(receipt.nativePin, pins.starstream);
assert.equal(receipt.observerSha256, Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"));
const raw = await Bun.stdin.text();
const request = JSON.parse(raw) as { protocol: string; inputs: { ast?: { $text?: string } } };
const source = request.inputs.ast?.$text;
assert.equal(request.protocol, "kink-implementation/6");
assert.equal(typeof source, "string");
const digest = Bun.CryptoHasher.hash("sha256", source!, "hex");
const sources = "case" in pins ? pins.case : pins.program;
assert.ok(sources.some(({ source_sha256 }) => source_sha256 === digest), "Expected an exact registered parser source");
assert.ok(mode === "--parse" || mode === "--parse-acceptance");
const response = Bun.spawnSync([oracle, mode], { stdin: Buffer.from(raw), stdout: "pipe", stderr: "pipe" });
assert.equal(response.exitCode, 0, response.stderr.toString());
await Bun.write(Bun.stdout, response.stdout);
