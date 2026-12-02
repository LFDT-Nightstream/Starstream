export const fixtures = {
  "match_expression.star": {
    origin: "starstream-to-wasm/tests/inputs/match_expression.star",
    native: { script_name: "get_bar" },
    action: { CallExport: { name: "get_bar", arguments: [] } },
  },
  "execute_nested_original.star": {
    native: { test_name: "Nested payload bindings and ordered alternatives" },
    action: { RunTest: { module: "execute_nested_original.star", index: 0 } },
  },
} as const;
