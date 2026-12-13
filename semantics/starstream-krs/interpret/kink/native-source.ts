import { join } from "node:path";
import bindings from "./native-sources.json";

export function programDigest(program: unknown): string {
  // Keep exact integer tokens, including i64 and u64 boundaries, and ignore
  // map key order. Module, declaration, action and argument order matter.
  const normalized = JSON.stringify(program, (_, value) =>
    value && typeof value === "object" && !Array.isArray(value) && !JSON.isRawJSON(value)
      ? Object.fromEntries(Object.entries(value).sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0))
      : value);
  return new Bun.CryptoHasher("sha256").update(normalized).digest("hex");
}

export type Program = { Modules: { entries: string[]; modules: { Module: { id: string } }[] } };

const byDigest = new Map(Object.values(bindings).map(binding => [binding.program, binding]));
if (byDigest.size !== Object.keys(bindings).length) throw new Error("Ambiguous native fixture binding");

export async function nativeSource(program: Program | undefined, entry: string): Promise<string> {
  if (!program?.Modules) throw new Error("Missing checked module graph");
  const { entries, modules } = program.Modules;
  if (entries.length !== 1 || entries[0] !== entry || modules[0]?.Module.id !== entry) {
    throw new Error("Native entry differs from checked graph");
  }
  const binding = byDigest.get(programDigest(program));
  if (!binding) throw new Error("No native source binding for checked program");
  if (modules.length !== 1 && !("paired" in binding && binding.paired)) {
    throw new Error("Unsupported native module graph");
  }
  const bytes = await Bun.file(join(import.meta.dir, binding.source)).arrayBuffer();
  if (new Bun.CryptoHasher("sha256").update(bytes).digest("hex") !== binding.sha256) {
    throw new Error("Native source differs from recorded bytes for " + binding.source);
  }
  return Buffer.from(bytes).toString("hex");
}
