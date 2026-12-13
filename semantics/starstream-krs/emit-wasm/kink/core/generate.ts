import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";

const sourceRoot = resolve(packageDirectory, "../../starstream-to-wasm/tests/inputs");
const casesDir = join(import.meta.dir, "cases");
const refusedDir = join(import.meta.dir, "refused");

type Case = { id: string; checked?: boolean; refused?: boolean };
type Fixture = { source: string; authored?: string; cases: Case[] };

const fixtures: Fixture[] = [
  {
    source: "add.star",
    cases: [{ id: "add-checked" }, { id: "add-wrapping", checked: false }],
  },
  {
    source: "if_expression.star",
    cases: [{ id: "conditional-value" }],
  },
  {
    source: "if_elseif_else.star",
    cases: [{ id: "conditional-unit" }],
  },
  {
    source: "while_simple.star",
    cases: [{ id: "unsupported-loop-body", refused: true }],
  },
  {
    source: "integer_radix.star",
    cases: [{ id: "integer-radix" }],
  },
  {
    source: "parameter_offset.star",
    authored: "fixtures/parameter_offset.star",
    cases: [{ id: "parameter-offset" }],
  },
  {
    source: "precedence.star",
    authored: "fixtures/precedence.star",
    cases: [{ id: "bitwise-precedence" }],
  },
  {
    source: "shl.star",
    authored: "fixtures/shl.star",
    cases: [{ id: "bitwise-shl" }],
  },
  {
    source: "shr.star",
    authored: "fixtures/shr.star",
    cases: [{ id: "bitwise-shr" }],
  },
];

const casesOnly = Bun.argv.includes("--cases-only");
await mkdir(casesDir, { recursive: true });
await mkdir(refusedDir, { recursive: true });

for (const { source, authored, cases } of fixtures) {
  const path = authored ? join(import.meta.dir, authored) : join(sourceRoot, source);
  const provenance = authored
    ? `semantics/starstream-krs/emit-wasm/kink/core/${authored}`
    : `starstream-to-wasm/tests/inputs/${source}`;
  const artifact = source.replace(/\.star$/, ".checked.json");
  const targetDir = cases.every((c) => c.refused) ? refusedDir : casesDir;
  if (!casesOnly) {
    const graph = loadModuleGraph(path);
    assert.deepEqual(graph.Modules.entries, [source]);
    const checkedGraph = elaborateGraph(graph);
    await Bun.write(join(targetDir, artifact), JSON.stringify(checkedGraph, null, 2) + "\n");
  }
  for (const entry of cases) {
    const outDir = entry.refused ? refusedDir : casesDir;
    await Bun.write(join(outDir, `${entry.id}.toml`), `[provenance]
found_by = ${JSON.stringify(provenance)}
reason = "Generated from the ${authored ? "authored fixture" : "upstream source"} through the Starstream checked graph handoff."

[inputs]
PGM = { "$data-file" = ${JSON.stringify(artifact)} }
ENTRY = ${JSON.stringify(source)}
CHECK_OVERFLOWS = ${entry.checked ?? true}

[expect]
halt = "stuck"
class = ${JSON.stringify(entry.refused ? "refused" : "finished")}
compare = ["k"]
[expect.cells]
k = { "$seq" = [] }
`);
  }
}
