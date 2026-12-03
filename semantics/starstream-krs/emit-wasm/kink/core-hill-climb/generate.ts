import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";

const sourceRoot = resolve(packageDirectory, "../../starstream-to-wasm/tests/inputs");
const generated = join(import.meta.dir, "generated");
type Case = { id: string; checked?: boolean; refused?: boolean };
type Fixture = { source: string; digest: string; authored?: string; cases: Case[] };
const fixtures: Fixture[] = [
  {
    source: "add.star",
    digest: "1d0858625f0d19ea9c6c90143d870a04625ab25484472094a976fc8b7021c6c3",
    cases: [{ id: "add-checked" }, { id: "add-wrapping", checked: false }],
  },
  {
    source: "if_expression.star",
    digest: "7b3dd3cc4f96869867c3cac0369d777c9882f30725fb6fefe5dcffe2c1053bd2",
    cases: [{ id: "conditional-value" }],
  },
  {
    source: "if_elseif_else.star",
    digest: "0c15f43aa31c28d73dadef054909ac438f46a7ebcf74ce1234671e4f09842b57",
    cases: [{ id: "conditional-unit" }],
  },
  {
    source: "while_simple.star",
    digest: "1dfa1fcc7929c20ef94057ccf8db198fe450472f05dcd721da7d5f3b4e9142d1",
    cases: [{ id: "unsupported-loop-body", refused: true }],
  },
  {
    source: "integer_radix.star",
    digest: "b9c9170b8ef6f415ce04fd21c7c334ffb4678c9763d0b85f6c93d597db0ad9af",
    cases: [{ id: "integer-radix" }],
  },
  {
    source: "parameter_offset.star",
    digest: "d6f0bb9aa87c957444625ed0216eaa74ed5ce17e62a1cce444285b41a3f6f128",
    authored: "typed-locals/parameter_offset.star",
    cases: [{ id: "parameter-offset" }],
  },
];

await mkdir(generated, { recursive: true });
for (const { source, digest, authored, cases } of fixtures) {
  const path = authored ? join(import.meta.dir, "..", authored) : join(sourceRoot, source);
  const provenance = authored
    ? `semantics/starstream-krs/emit-wasm/kink/${authored}`
    : `starstream-to-wasm/tests/inputs/${source}`;
  const bytes = await Bun.file(path).bytes();
  assert.equal(new Bun.CryptoHasher("sha256").update(bytes).digest("hex"), digest, source);
  const graph = loadModuleGraph(path);
  assert.deepEqual(graph.Modules.entries, [source]);
  const checkedGraph = elaborateGraph(graph);
  const artifact = source.replace(/\.star$/, ".checked.json");
  await Bun.write(join(generated, artifact), JSON.stringify(checkedGraph, null, 2) + "\n");
  for (const entry of cases) {
    await Bun.write(join(generated, entry.id + ".toml"), `[provenance]
found_by = "${provenance}"
reason = "Generated from the ${authored ? "authored control" : "pinned source"} through the Starstream checked graph handoff."

[inputs]
PGM = { "$data-file" = "${artifact}" }
ENTRY = "${source}"
CHECK_OVERFLOWS = ${entry.checked ?? true}

[expect]
halt = "stuck"
class = "${entry.refused ? "refused" : "finished"}"
compare = ["k"]
[expect.cells]
k = { "$seq" = [] }
`);
  }
}
