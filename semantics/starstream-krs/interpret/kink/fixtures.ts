import cardanoBindings from "../../../cardano-ledger-krs/starstream-wit-bindings.json";

export const executionFixtures = [
  {
    fixture: "interpret/kink/fixtures/execution/return-unreachable-tail.star",
    nativeDefect: true,
    actions: [{ CallScript: { name: "skip_remainder", arguments: [41] } }],
    outcome: "completed",
    observations: ["script:skip_remainder:i64:42"],
  },
  {
    fixture: "../../starstream-to-wasm/tests/inputs/if_elseif_else.star",
    actions: [{ CallScript: { name: "main", arguments: [] } }],
    outcome: "completed",
    observations: ["script:main:unit"],
  },
  {
    fixture: "interpret/kink/fixtures/execution/scalar-locals.star",
    actions: [
      { CallScript: { name: "shadow", arguments: [20, true] } },
      { CallScript: { name: "shadow", arguments: [20, false] } },
      { CallScript: { name: "parameter_shadow", arguments: [1] } },
      { CallScript: { name: "later_assignment", arguments: [256] } },
    ],
    outcome: "completed",
    observations: ["script:shadow:i16:10", "script:shadow:i16:21", "script:parameter_shadow:i8:2",
      "script:later_assignment:bool:false"],
  },
  {
    fixture: "../../starstream-to-wasm/tests/inputs/add.star",
    actions: [{ CallScript: { name: "add", arguments: [7, 5] } }],
    outcome: "completed",
    observations: ["script:add:i64:12"],
  },
  {
    fixture: "../../starstream-to-wasm/tests/inputs/if_expression.star",
    actions: [{ CallScript: { name: "main", arguments: [] } }],
    outcome: "completed",
    observations: ["script:main:i64:2"],
  },
  {
    fixture: "interpret/kink/fixtures/arithmetic/upstream-i64/overflow-i64-max-plus-one.star",
    actions: [{ CallScript: { name: "overflow_test", arguments: [] } }],
    outcome: "trap",
    observations: [],
  },
  {
    fixture: "interpret/kink/fixtures/arithmetic/integer-matrix-u64.star",
    actions: [
      { CallScript: { name: "add", arguments: [{ $int: "18446744073709551614" }, 1] } },
    ],
    outcome: "completed",
    observations: ["script:add:u64:18446744073709551615"],
  },
];

export const resourceFixtures = [
  {
    fixture: "interpret/kink/fixtures/resources/source-utxo-continuation.star",
    actions: [
      { Construct: { handle: "v", resource: "Meter", constructor: "open", arguments: [40] } },
      { Inspect: { handle: "v", field: "count" } },
      { CheckMethod: { handle: "v", method: "advance" } },
      { Call: { handle: "v", method: "tick", arguments: [] } },
      { Call: { handle: "v", method: "read", arguments: [] } },
      { Call: { handle: "v", method: "advance", arguments: [] } },
      { Inspect: { handle: "v", field: "count" } },
      { CheckMethod: { handle: "v", method: "read" } },
      { Call: { handle: "v", method: "advance", arguments: [] } },
      { Inspect: { handle: "v", field: "count" } },
      { CheckMethod: { handle: "v", method: "advance" } },
    ],
    outcome: "completed",
    observations: [
      "state:v:0:suspended:1:count:40",
      "method:v:advance:true",
      "result:0:41",
      "state:v:0:suspended:2:count:43",
      "method:v:read:true",
      "state:v:0:retired:0:count:46",
      "method:v:advance:false",
    ],
  },
  {
    fixture: "interpret/kink/fixtures/resources/abi-then-plain-yield.star",
    actions: [
      { Construct: { handle: "v", resource: "Delayed", constructor: "create", arguments: [2147483647] } },
      { CheckMethod: { handle: "v", method: "tick" } },
      { Call: { handle: "v", method: "tick", arguments: [] } },
      { InspectLifecycle: { handle: "v" } },
      { CheckMethod: { handle: "v", method: "tick" } },
    ],
    outcome: "completed",
    observations: [
      "method:v:tick:true",
      "lifecycle:v:0:suspended:2",
      "method:v:tick:false",
    ],
  },
];

export const moduleFixture = {
  fixture: "syntax/kink/fixtures/modules/entry.star",
  actions: [
    { CallScript: { name: "entry", arguments: [] } },
    { CallScript: { name: "dependency_value", arguments: [] } },
    { CallScript: { name: "leaf_value", arguments: [] } },
  ],
  outcome: "completed",
  observations: ["script:entry:i64:7", "script:dependency_value:i64:11", "script:leaf_value:i64:13"],
};

export const cardanoFixture = {
  fixture: "interpret/kink/fixtures/execution/runtime-cardano-context.star",
  witBindings: cardanoBindings,
  actions: [{ CallScript: { name: "context", arguments: [] } }],
  replies: [{ Result: { id: 0, value: 4000 } }, { Result: { id: 1, value: 8192 } }],
  outcome: "completed",
  observations: [
    "host:starstream:std/cardano:block-height",
    "host:starstream:std/cardano:current-slot",
    "script:context:i64:8192",
  ],
};

export const upstreamBlockheightFixture = {
  fixture: "../../starstream-to-wasm/tests/inputs/blockheight.star",
  witBindings: cardanoBindings,
  actions: [
    { CallScript: { name: "reexport", arguments: [] } },
    { CallScript: { name: "second", arguments: [] } },
  ],
  replies: [
    { Result: { id: 0, value: 8 } },
    { Result: { id: 1, value: 13 } },
    { Result: { id: 2, value: 21 } },
    { Result: { id: 3, value: 34 } },
  ],
  outcome: "completed",
  observations: [
    "host:starstream:std/cardano:block-height",
    "host:starstream:std/cardano:block-height",
    "script:reexport:i64:13",
    "host:starstream:std/cardano:block-height",
    "host:starstream:std/cardano:block-height",
    "script:second:i64:34",
  ],
};
