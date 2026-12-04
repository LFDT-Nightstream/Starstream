const migrated = "interpret/kink/fixtures/effects";
const upstream = "../../starstream-to-wasm/tests/inputs";
const archived = "semantics/starstream-krs/kink/parameterized";

type EventIdentity = { abi: string; nativeName: string; sourceAbi: string; sourceName: string };
const log = (sourceAbi: "Effects" | "Foo"): EventIdentity =>
  ({ abi: sourceAbi.toLowerCase(), nativeName: "log", sourceAbi, sourceName: "Log" });
const hello: EventIdentity = { abi: "foo", nativeName: "hello", sourceAbi: "Foo", sourceName: "Hello" };

type EffectFixture = {
  id: string;
  file: string;
  witness: string;
  event?: EventIdentity;
} & ({ name: string; test?: never } | { test: { index: number; nativeLabel: string } });

function embedded(id: string, file: string, index: number, nativeLabel: string, witness: string, event?: EventIdentity): EffectFixture {
  return { id, file, test: { index, nativeLabel }, witness, event };
}

export const cases: EffectFixture[] = [
  ...[
    ["empty-handler", "Empty handler and routine return"],
    ["handler-search", "Handler search and value argument"],
    ["handler-return", "Return from unit handler"],
    ["handler-overflow", "Unsigned handler result overflows"],
  ].map(([id, description], index) => embedded(id, `${migrated}/effect-handler-boundaries.star`, index, description,
      `${archived}/effect-handler-boundaries.star#${id}`, log("Effects"))),
  {
    id: "multiple-effect-abis",
    file: `${migrated}/multiple-effect-abis.star`,
    name: "main",
    witness: `${archived}/multiple-effect-abis.star`,
  },
  embedded("nested-handler-scope", `${upstream}/effect_recursion.star`, 0, "test0",
    "inputs/effect_recursion.star/test-1", log("Effects")),
  embedded("early-return-cleanup", `${upstream}/effect_early_return.star`, 0, "Test",
    "inputs/effect_early_return.star/test-1"),
  embedded("raise-event-order", `${upstream}/effect_raise.star`, 0, "Test",
    "inputs/effect_raise.star/test-1", log("Foo")),
  embedded("raise-parameter-result", `${upstream}/effect_raise_params.star`, 0, "Test",
    "inputs/effect_raise_params.star/test-1", log("Foo")),
  embedded("unhandled-effect", `${upstream}/effect_raise_params.star`, 1, "Unhandled",
    "inputs/effect_raise_params.star/test-2"),
  embedded("outer-instance-handler", `${upstream}/effect_outer_handler.star`, 0, "Effect search reaches outer instance handler",
    "inputs/effect_outer_handler.star/test-1", log("Effects")),
  embedded("direct-event-payload", `${upstream}/events.star`, 0, "Simple Emit",
    "inputs/events.star/test-1", hello),
  embedded("called-event-payload", `${upstream}/events.star`, 1, "Call Main",
    "inputs/events.star/test-2", hello),
  embedded("handler-owns-moved-handle", `${upstream}/effect_handle_param.star`, 0,
    "Handler takes the UTXO handle moved into an effect", "inputs/effect_handle_param.star/test-1", log("Effects")),
  embedded("use-after-raise", `${upstream}/effect_handle_param.star`, 1,
    "Using a UTXO handle after raising it traps", "inputs/effect_handle_param.star/test-2", log("Effects")),
  embedded("use-after-upcast", `${upstream}/utxo_upcast_move.star`, 0, "Upcasting a UTXO twice traps",
    "inputs/utxo_upcast_move.star/test-1"),
  embedded("use-after-pass", `${upstream}/utxo_upcast_move.star`, 1, "Passing a UTXO to a function twice traps",
    "inputs/utxo_upcast_move.star/test-2"),
  embedded("use-after-struct-pass", `${upstream}/utxo_upcast_move.star`, 2,
    "Reading a handle field of a moved struct traps", "inputs/utxo_upcast_move.star/test-3"),
  embedded("effect-after-scope-pop", `${migrated}/effect-scope-pop.star`, 0, "Raise after scope exit",
    "starstream-proving-runtime/tests/runtime_e2e.rs::effect_raised_after_its_scope_is_popped_is_unhandled"),
];
