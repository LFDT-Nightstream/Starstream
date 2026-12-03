import { join, resolve } from "node:path";

export const packageDirectory = Bun.env.STARSTREAM_KRS_DIR
  ? resolve(Bun.env.STARSTREAM_KRS_DIR)
  : resolve(import.meta.dir, "../../..");

const payload = (head: "I64" | "Bool") => ({ Tuple: { members: { More: { head, rest: "End" } } } });

export const fixtures = [
  {
    entry: "option-result-export.star", name: "option_value", nativeLine: 301,
    type: { Enum: { representation: "Option", variants: [
      { Case: { name: "None", payload: "Unit" } },
      { Case: { name: "Some", payload: payload("I64") } },
    ] } },
    cases: [
      { id: "option-some", argument: true, index: 1, fields: [-17] },
      { id: "option-none", argument: false, index: 0, fields: [] },
    ],
  },
  {
    entry: "result-result-export.star", name: "result_value", nativeLine: 302,
    type: { Enum: { representation: "Result", variants: [
      { Case: { name: "Ok", payload: payload("I64") } },
      { Case: { name: "Err", payload: payload("Bool") } },
    ] } },
    cases: [
      { id: "result-ok", argument: true, index: 0, fields: [42] },
      { id: "result-err", argument: false, index: 1, fields: [false] },
    ],
  },
] as const;

export function sourcePath(entry: string) {
  return join(import.meta.dir, "fixtures", entry);
}
