import { resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";

export const repository = resolve(packageDirectory, "../..");
const inputs = "starstream-to-wasm/tests/inputs";
const multifile = "starstream-to-wasm/tests/multifile/public_utxo";

export const modules = {
  "utxo_public.star": { directory: inputs, companions: [] },
  "score.star": { directory: inputs, companions: [] },
  "main.star": { directory: multifile, companions: ["counter.star"] },
};

export const cases = [
  { id: "empty-yield", entry: "utxo_public.star", index: 0, label: "Public methods at an empty yield" },
  { id: "explicit-abi", entry: "utxo_public.star", index: 1, label: "Public methods alongside an explicit ABI" },
  { id: "three-yields", entry: "utxo_public.star", index: 2, label: "Storage updates and public resume across three yields" },
  { id: "nested-yield", entry: "utxo_public.star", index: 3, label: "Public methods in another constructor's nested yield" },
  { id: "chained-call", entry: "utxo_public.star", index: 4, label: "Constructor call chaining" },
  { id: "score", entry: "score.star", index: 0, label: "A Simple Example" },
  { id: "imported-utxo", entry: "main.star", index: 0, label: "Call a public method on an imported UTXO" },
] as const satisfies readonly { id: string; entry: keyof typeof modules; index: number; label: string }[];

type CheckedTest = { Test?: { description: { Named?: { value: string } } } };
type CheckedModule = { Module: { id: string; program: { Definitions: { definitions: CheckedTest[] } } } };

export function assertTestSelector(checked: unknown, { entry, index, label }: typeof cases[number]) {
  const { Modules } = checked as { Modules: { modules: CheckedModule[] } };
  const definitions = Modules.modules.find(({ Module }) => Module.id === entry)?.Module.program.Definitions.definitions;
  const found = definitions?.filter(({ Test }) => Test !== undefined)[index]?.Test?.description.Named?.value;
  if (found !== label) throw new Error(`Expected test ${label} at ${entry} index ${index}, got ${found}`);
}
