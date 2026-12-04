import assert from "node:assert/strict";
import { join } from "node:path";

type Source = { source_sha256: string; accepted: boolean; message?: string };
const pins = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "PROVENANCE.toml")).text()) as
  { starstream: string; observer_sha256: string; adapter_source_sha256: string; case: Source[] };
const oracle = Bun.env.STARSTREAM_TARGET_PARSER_ORACLE;
assert.ok(oracle, "Set STARSTREAM_TARGET_PARSER_ORACLE to the frozen native parser");
const attestation = await Bun.file(oracle + ".provenance.json").json() as {
  nativePin: string; observerSha256: string; nativeAdapterSha256: string;
};
assert.equal(attestation.nativePin, pins.starstream);
assert.equal(attestation.observerSha256, pins.observer_sha256);
assert.equal(attestation.observerSha256, Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"));
assert.equal(attestation.nativeAdapterSha256, pins.adapter_source_sha256);
const raw = await Bun.stdin.text();
const request = JSON.parse(raw) as { protocol: string; inputs: { ast?: { $text?: string } } };
assert.equal(request.protocol, "kink-implementation/6");
const source = request.inputs.ast?.$text;
assert.equal(typeof source, "string");
const digest = Bun.CryptoHasher.hash("sha256", source!, "hex");
const control = pins.case.find(({ source_sha256 }) => source_sha256 === digest);
assert.ok(control, "Expected an exact registered parser source");
const native = Bun.spawnSync([oracle, "--parse"], { stdin: Buffer.from(raw) });
assert.equal(native.exitCode, 0, native.stderr.toString());
const response = JSON.parse(native.stdout.toString()) as { end: string; message?: string };
assert.equal(response.end, control.accepted ? "final" : "rejected");
if (!control.accepted) assert.equal(response.message, control.message);
await Bun.write(Bun.stdout, native.stdout);
