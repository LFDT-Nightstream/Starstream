import { expect, test } from "bun:test";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import cardano from "../../cardano-ledger-krs/starstream-wit-bindings.json";
import { parseSource } from "../syntax/run";
import { checkAst, checkGraph } from "./run";

// The catalog supplies implementations for declarations. It must not create
// a new declaration merely by supplying a signature under the same prefix.
const [height, slot] = cardano.$map;
const extra = ["starstream:std/cardano#heightExtra", height[1]];
const scenarios = [
  { member: "blockHeight", available: [height, extra], accepted: true },
  { member: "heightExtra", available: [height, extra], accepted: false },
  { member: "blockHeight", available: [slot], accepted: false },
];

for (const form of ["named", "interface", "package"]) {
  test(form + " WIT imports require both declaration and availability", () => {
    const root = mkdtempSync(join(tmpdir(), "starstream-catalog-"));
    try {
      for (const { member, available, accepted } of scenarios) {
        const [imports, call] = form === "named"
          ? ["{ " + member + " } from starstream:std/cardano", member]
          : form === "interface"
            ? ["ctx from starstream:std/cardano", "ctx::" + member]
            : ["ctx from starstream:std", "ctx::cardano::" + member];
        const id = "catalog.star";
        const path = join(root, id);
        writeFileSync(path, "import " + imports + ";\nscript fn probe() -> i64 { runtime " + call + "() }\n");
        const source = parseSource(path);
        const catalog = { $map: available };
        const graph = { Modules: { entries: [id], modules: [{ Module: { id, source, imports: { $map: [] } } }] } };
        for (const result of [checkAst(source, catalog), checkGraph(graph, catalog)]) {
          // An unavailable named signature is diagnosed at import time.
          // A namespace still imports the available sibling, then fails at use.
          const missingSignature = form === "named" && !accepted && member === "blockHeight";
          const expected = accepted ? "completed" : missingSignature ? "unsupported" : "rejected";
          expect(result.cells.outcome, call + " " + result.cells.reason).toBe(expected);
          if (missingSignature) expect(result.cells.reason).toBe("wit-import");
          if (accepted) {
            const artifact = JSON.stringify(result.cells.typed_module_graph ?? result.cells.typed_program);
            expect(artifact).toContain('"name":"block-height"');
            expect(artifact).not.toContain("heightExtra");
          }
        }
      }
    } finally {
      rmSync(root, { recursive: true });
    }
  }, 240_000);
}
