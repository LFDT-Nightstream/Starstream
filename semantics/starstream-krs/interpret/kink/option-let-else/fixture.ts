export const entry = "let_else.star";
export const target = "unwrap_or_zero";
export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const sourcePath = `starstream-to-wasm/tests/inputs/${entry}`;
export const snapshotPath = `starstream-to-wasm/tests/snapshots/inputs@${entry}.snap`;

export const cases = [
  { id: "some-negative", argument: { Variant: { index: 1, fields: [-17] } }, returned: -17 },
  { id: "none", argument: { Variant: { index: 0, fields: [] } }, returned: 0 },
];
