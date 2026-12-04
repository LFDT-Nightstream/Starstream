import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { nativeSource, oraclePath } from "./provenance";

const [archive, artifacts, output] = Bun.argv.slice(2);
assert.ok(archive && artifacts && output && Bun.argv.length === 5,
  "Usage: bun link-native.ts <prepared pinned archive> <Cargo artifacts JSONL> <output directory>");
await mkdir(output, { recursive: true });
const link = join(import.meta.dir, "../../component-exports/original-single-file/link-native.ts");
const result = Bun.spawnSync(["bun", link, archive, artifacts, oraclePath(output), nativeSource, "--with-wit-decoder"],
  { stdout: "inherit", stderr: "inherit" });
assert.equal(result.exitCode, 0, "Pinned workspace import observer link failed");
