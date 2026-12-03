import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join } from "node:path";

export const entry = "prelude.star";
export const sourceFile = join(import.meta.dir, entry);

function tuplePayload(head: string) {
  return { Tuple: { members: { More: { head, rest: "End" } } } };
}

function payloadField(slot: number, ty: string) {
  return [{ Field: { index: 0, slot, ty } }];
}

const result = {
  type: { Enum: { representation: "Result", variants: [
    { Case: { name: "Ok", payload: tuplePayload("I64") } },
    { Case: { name: "Err", payload: tuplePayload("Bool") } },
  ] } },
  bindings: [payloadField(1, "I64"), payloadField(2, "Bool")],
};
const option = {
  type: { Enum: { representation: "Option", variants: [
    { Case: { name: "None", payload: "Unit" } },
    { Case: { name: "Some", payload: tuplePayload("I64") } },
  ] } },
  bindings: [[], payloadField(1, "I64")],
};

export const cases = [
  { name: "result_ok", expected: 42, ...result, index: 0, fields: [{ Integer: { ty: "I64", value: 42 } }] },
  { name: "result_err", expected: -23, ...result, index: 1, fields: [{ Boolean: { value: false } }] },
  { name: "option_some", expected: 31, ...option, index: 1, fields: [{ Integer: { ty: "I64", value: 31 } }] },
  { name: "option_none", expected: -11, ...option, index: 0, fields: [] },
];

type Arm = { Case: { index: number; bindings: unknown[] } };
type Match = { MatchVariants: { subject: unknown; arms: Arm[] } };
type Script = {
  name: string;
  result: unknown;
  body: { LetValue: { ty: unknown; slot: number; value: unknown; next: Match } };
};
type Module = { id: string; program: { Definitions: { definitions: { Script: Script }[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: { Module: Module }[] } };

export function assertCheckedConstructors(artifact: unknown) {
  const { Modules } = artifact as CheckedGraph;
  deepStrictEqual(Modules.entries, [entry]);
  strictEqual(Modules.modules.length, 1);
  const { Module } = Modules.modules[0];
  strictEqual(Module.id, entry);
  const { definitions } = Module.program.Definitions;
  strictEqual(definitions.length, cases.length);
  for (const { name, type, index, fields, bindings } of cases) {
    const script = definitions.find(({ Script }) => Script.name === name)?.Script;
    ok(script, `Missing checked script ${name}`);
    strictEqual(script.result, "I64", name);
    const { ty, slot, value, next } = script.body.LetValue;
    strictEqual(slot, 0, name);
    deepStrictEqual(ty, type, name);
    deepStrictEqual(value, { Variant: { index, fields, ty: type } }, name);
    const { subject, arms } = next.MatchVariants;
    deepStrictEqual(subject, { ValueLocal: { slot, ty: type } }, name);
    deepStrictEqual(arms.map(({ Case }) => ({ index: Case.index, bindings: Case.bindings })),
      bindings.map((bindings, index) => ({ index, bindings })), name);
  }
}
