export const entry = "option_result.star";
export const target = "run";
export const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const sourcePath = `starstream-to-wasm/tests/inputs/${entry}`;
export const snapshotPath = `starstream-to-wasm/tests/snapshots/inputs@${entry}.snap`;

export type Variant = { Variant: { index: number; fields: (number | boolean)[] } };
function variant(index: number, fields: (number | boolean)[]): Variant {
  return { Variant: { index, fields } };
}

export const cases = [
  { id: "some-err", option: variant(1, [-17]), result: variant(1, [false]) },
  { id: "none-ok", option: variant(0, []), result: variant(0, [11]) },
];

export function argumentsFor({ option, result }: typeof cases[number]) {
  return [{ Record: { fields: [option] } }, result];
}
