import { strictEqual } from "node:assert/strict";
import { join } from "node:path";
import { emitBoundary, readFixture } from "./fixture";

const binary = Bun.env.STARSTREAM_NATIVE_LOADED_TOKEN_ORACLE ??
  join(import.meta.dir, "../../handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const result = Bun.spawnSync([binary, "--capture-loaded-token-entry-storage"], {
  stdin: Buffer.from(JSON.stringify({ protocol: "kink-implementation/6", inputs: await readFixture() })),
  stdout: "pipe", stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString());
type Boundary = Parameters<typeof emitBoundary>[0];
const { end, cells } = JSON.parse(result.stdout.toString()) as {
  end: string;
  cells: Omit<Boundary, "storage_boundary"> & {
    storage_boundary: Omit<Boundary["storage_boundary"], "width"> & { ty: string };
  };
};
strictEqual(end, "final");
const { ty, ...storage } = cells.storage_boundary;
strictEqual(ty, "I64");
emitBoundary({ entry_binding: cells.entry_binding, storage_boundary: { width: 64, ...storage } });
