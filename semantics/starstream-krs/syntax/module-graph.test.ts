import { expect, test } from "bun:test";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { loadModuleGraph } from "./module-graph";
import { checkGraph } from "../typecheck/run";

test("an explicit binary entry reaches the graph checker", () => {
  const root = mkdtempSync(join(tmpdir(), "starstream-binary-entry-"));
  try {
    const file = join(root, "entry.wasm");
    writeFileSync(file, Buffer.from("0061736d01000000", "hex"));
    const graph = loadModuleGraph(file);
    expect(graph.Modules.entries).toEqual(["entry.wasm"]);
    expect(checkGraph(graph).cells.reason).toBe("wasm-module-entry");
  } finally {
    rmSync(root, { recursive: true });
  }
}, 60_000);
