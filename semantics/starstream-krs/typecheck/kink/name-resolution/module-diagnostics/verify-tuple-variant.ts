import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Arm = { Case: { index: number; bindings: unknown[]; body: unknown } };
type Script = { name: string; body: { LetValue: { next: { MatchVariants: { arms: Arm[] } } } } };
type Module = {
  id: string;
  program: { Definitions: { definitions: (string | { Script?: Script })[] } };
};
type Graph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };

const directory = new URL("./fixtures/", import.meta.url);
const control = await Bun.file(new URL("tuple-variant-pattern.star", directory)).text();
const declarations = await Bun.file(new URL("readings.star", directory)).text();
const bytes = (source: string) => ({ $hex: Buffer.from(source).toString("hex") });

async function check(source: string) {
  return checkGraph(await loadFixtureGraph({
    workspace: true,
    entry_path: "main.star",
    source: bytes(source),
    fixture_paths: ["readings.star"],
    fixture_sources: [bytes(declarations)],
  }));
}

const result = await check(control);
strictEqual(result.class, "finished");
const { Modules: { modules } } = result.cells.typed_module_graph as Graph;
const importer = modules.map((module) => "Module" in module ? module.Module : module.Linked)
  .find(({ id }) => id === "main.star");
const run = importer?.program.Definitions.definitions
  .flatMap((definition) => typeof definition !== "string" && definition.Script ? [definition.Script] : [])
  .find(({ name }) => name === "run");
ok(run);
const sample = run.body.LetValue.next.MatchVariants.arms.find(({ Case }) => Case.index === 1)?.Case;
ok(sample);
deepStrictEqual(sample.bindings, [
  { Field: { index: 0, slot: 1, ty: "I64" } },
  { Field: { index: 2, slot: 2, ty: "I64" } },
]);
deepStrictEqual(sample.body, {
  Tail: {
    value: {
      Binary: {
        op: "Subtract",
        ty: "I64",
        left: { Local: { slot: 1, ty: "I64" } },
        right: { Local: { slot: 2, ty: "I64" } },
      },
    },
  },
});

for (const [pattern, reason] of [
  ["first, last,", "enum-payload-mismatch"],
  ["first, _, _, last,", "enum-payload-mismatch"],
  ["first, _, first,", "duplicate-local"],
]) {
  const result = await check(control.replace("first, _, last,", pattern));
  strictEqual(result.class, "refused");
  strictEqual(result.reason, reason);
}
console.log("Tuple variant bindings retain field positions, reject wrong arity, and reject duplicate names");
