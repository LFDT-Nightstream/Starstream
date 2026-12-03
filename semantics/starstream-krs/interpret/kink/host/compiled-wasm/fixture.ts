import { resolve } from "node:path";
import { packageDirectory } from "../../../../krs-run";

export const artifact = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
export const exportName = "sha256-u64";
export const wasmPath = Bun.env.STARSTREAM_UPSTREAM_SHA256LIB ?? resolve(packageDirectory, "../..", artifact);

export async function instantiateHash() {
  const binary = await WebAssembly.compile(await Bun.file(wasmPath).arrayBuffer());
  const instance = await WebAssembly.instantiate(binary);
  const hash = instance.exports[exportName];
  if (typeof hash !== "function") throw new Error(`Expected ${exportName} on ${wasmPath}`);
  return (input: bigint) => {
    const result: unknown = hash(BigInt.asIntN(64, input));
    if (typeof result !== "bigint") throw new Error(`Expected i64 Wasm result from ${exportName}`);
    return BigInt.asUintN(64, result);
  };
}

export const checkedCaller = {
  Definitions: { definitions: [{ Script: {
    name: "hash",
    parameters: [{ Parameter: { name: "input", slot: 0, ty: "U64" } }],
    result: "U64",
    body: { Tail: { value: { Call: {
      callee: { Wasm: { artifact, export: exportName } },
      arguments: [{ Argument: { slot: 0, ty: "U64" } }],
      result: "U64",
      origin: "Unlocated",
    } } } },
  } }] },
};
