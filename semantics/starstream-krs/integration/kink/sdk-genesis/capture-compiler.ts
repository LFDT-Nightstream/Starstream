import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";

const [sourceRoot, compilerPath, outputDirectory] = Bun.argv.slice(2);
assert.ok(sourceRoot && compilerPath && outputDirectory,
  "Usage: bun capture-compiler.ts FROZEN_SOURCE COMPILER_WASM OUTPUT_DIRECTORY");
const root = resolve(sourceRoot);
const output = resolve(outputDirectory);
const registration = Bun.TOML.parse(await Bun.file(new URL(
  "../../../docs/sdk-genesis-fixture.toml", import.meta.url,
)).text()) as {
  starstream: string;
  native_source: string;
  native_source_sha256: string;
  compiler_input: {
    entry: string; base_source: string; base_sha256: string;
    append_utf8: string; bytes: number; sha256: string;
  };
  compiler_capture: {
    compiler_wasm_sha256: string; compiler_bridge_sha256: string; digest_bridge_sha256: string;
    component_bytes: number; component_sha256: string; contract_digest: string;
  };
};
const sha256 = (bytes: string | Uint8Array) => Bun.CryptoHasher.hash("sha256", bytes, "hex");
const input = registration.compiler_input;
const capture = registration.compiler_capture;
const compilerBridge = join(root, "starstream-js/src/wasm-compiler.ts");
const digestBridge = join(root, "starstream-js/src/digest.ts");
const [compiler, base, test, compilerBridgeBytes, digestBridgeBytes] = await Promise.all([
  Bun.file(compilerPath).bytes(),
  Bun.file(join(root, input.base_source)).text(),
  Bun.file(join(root, registration.native_source)).bytes(),
  Bun.file(compilerBridge).bytes(),
  Bun.file(digestBridge).bytes(),
]);
assert.equal(sha256(compiler), capture.compiler_wasm_sha256);
assert.equal(sha256(base), input.base_sha256);
assert.equal(sha256(test), registration.native_source_sha256);
assert.equal(sha256(compilerBridgeBytes), capture.compiler_bridge_sha256);
assert.equal(sha256(digestBridgeBytes), capture.digest_bridge_sha256);

const { WasmCompiler } = await import(pathToFileURL(compilerBridge).href);
const { digest, encodeDigest, parseDigest } = await import(pathToFileURL(digestBridge).href);
const module = await WebAssembly.compile(compiler);
const source = base + input.append_utf8;
assert.equal(Buffer.byteLength(source), input.bytes);
assert.equal(sha256(source), input.sha256);
const compile = async () => (await WasmCompiler.instantiate(module)).compile(input.entry, { [input.entry]: source });
const first = await compile();
assert.deepEqual(await compile(), first);
assert.equal(first.diagnostics, "");
assert.equal(first.component.byteLength, capture.component_bytes);
assert.equal(Buffer.from(first.component).subarray(0, 8).toString("hex"), "0061736d0d000100");
const rawDigest = await digest(first.component);
const encodedDigest = encodeDigest(rawDigest);
assert.equal(Buffer.from(rawDigest).toString("hex"), sha256(first.component));
assert.equal(sha256(first.component), capture.component_sha256);
assert.equal(encodedDigest, capture.contract_digest);
assert.deepEqual(parseDigest(encodedDigest), rawDigest);

await mkdir(output, { recursive: true });
await Bun.write(join(output, "score.component.wasm"), first.component);
await Bun.write(join(output, "contract.sha256"), rawDigest);
console.log(JSON.stringify({
  starstream: registration.starstream,
  entry: input.entry,
  source_sha256: input.sha256,
  compiler_wasm_sha256: capture.compiler_wasm_sha256,
  component_sha256: capture.component_sha256,
  contract_digest: encodedDigest,
  identical_fresh_instances: 2,
}));
