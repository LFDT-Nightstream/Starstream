export const fixtures = [
  { entry: "effect_outer_handler.star", test: "Effect search reaches outer instance handler", export: "test9", index: 0 },
  { entry: "token_attach.star", test: "Attach a token to concrete utxos", export: "test19", index: 0 },
  { entry: "effect_early_return.star", test: "Test", export: "test0", index: 0 },
  { entry: "effect_raise.star", test: "Test", export: "test2", index: 0 },
  { entry: "effect_raise_params.star", test: "Test", export: "test5", index: 0 },
  { entry: "effect_recursion.star", test: "test0", export: "test0", index: 0, anonymous: true },
  { entry: "events.star", test: "Simple Emit", export: "test1", index: 0 },
  { entry: "events.star", test: "Call Main", export: "test2", index: 1 },
] as const;
