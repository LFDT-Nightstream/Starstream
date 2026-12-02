import { strictEqual } from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";

const generated = join(import.meta.dir, "generated");
const output = join(generated, "spinner.component.wasm");
const oracle = Bun.env.STARSTREAM_SPINNER_ORACLE ?? join(import.meta.dir, "../observe-native");
await mkdir(generated, { recursive: true });
const child = Bun.spawnSync([oracle, join(import.meta.dir, "../spinner.star"), output]);
strictEqual(child.exitCode, 0, child.stderr.toString());
const captured = await Bun.file(join(import.meta.dir, "native-ledger.json")).json() as { contract: string };
const digest = new Bun.CryptoHasher("sha256").update(await Bun.file(output).bytes()).digest("hex");
strictEqual(digest, captured.contract);
