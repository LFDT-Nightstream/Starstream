import { expect, test } from "bun:test";
import { join } from "node:path";
import { parseSource } from "../syntax/run";
import { elaborateAst, elaborateGraph } from "../typecheck/run";
import catalog from "../../cardano-ledger-krs/starstream-wit-bindings.json";

test("both checker facets preserve the yielding handler clause before guest refusal", async () => {
  const id = "handler-clause.star";
  const source = parseSource(join(import.meta.dir, "kink/fixtures/effects", id));
  const graph = { Modules: { entries: [id], modules: [{ Module: { id, source, imports: { $map: [] } } }] } };
  const saved = (mode: string) => Bun.file(join(import.meta.dir, "kink/cases/artifacts/handler-clause-" + mode + ".json")).json();
  expect(elaborateAst(source)).toEqual(await saved("single"));
  expect(elaborateGraph(graph)).toEqual(await saved("graph"));
}, 120_000);

test("Cardano replies exercise the artifact checked from the native fixture and host catalog", async () => {
  const root = join(import.meta.dir, "../../cardano-ledger-krs/kink");
  const source = parseSource(join(root, "context.star"));
  expect(elaborateAst(source, catalog)).toEqual(await Bun.file(join(root, "cases/context.typed.json")).json());
}, 120_000);
