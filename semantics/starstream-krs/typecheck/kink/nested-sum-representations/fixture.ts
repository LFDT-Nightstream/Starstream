import { join } from "node:path";

export const fixtures = ["nested-cross-representation", "nested-reordered-cases", "nested-wrong-width"] as const;
export type Fixture = typeof fixtures[number];

export const sourcePath = (id: Fixture) => join(import.meta.dir, "fixtures", id + ".star");
export const generated = join(import.meta.dir, "generated");
export const checksum = (source: Uint8Array) => new Bun.CryptoHasher("sha256").update(source).digest("hex");
