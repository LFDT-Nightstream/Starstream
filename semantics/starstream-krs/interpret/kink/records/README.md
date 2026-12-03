# Record storage and host boundaries

This corpus runs a checked record through an export argument, a constructor, and a suspended resource checkpoint.
The generator captures the created checkpoint and feeds it into the spend case, which passes the restored value to a host call.
The queries verify field order, the process attributed to the call, and an integer above JavaScript's safe range.
The malformed cases omit an export argument's record field and place an out-of-range `u8` in a checkpoint and a host reply.
The source case writes its effectful initializers in reverse order and witnesses the declaration order used by the native compiler. [Source fixture](field-order.star)

From `semantics/starstream-krs`, run the generator using the configured `KRS`.

```sh
bun interpret/kink/records/generate.ts
"$KRS" kink emit --corpus interpret/kink/records
"$KRS" kink query --corpus interpret/kink/records --locked
```

## Native initializer order

From the same directory, run the source fixture through the native compiler and Wasmtime with two scripted host replies.

```sh
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun -e '
const source = Buffer.from(await Bun.file("interpret/kink/records/field-order.star").arrayBuffer());
console.log(JSON.stringify({
  protocol: "kink-implementation/6",
  inputs: {
    source: { $hex: source.toString("hex") },
    actions: [{ CallScript: { name: "make_context", arguments: [] } }],
    host_replies: [11, 22].map((value, id) => ({ Result: { id, value } })),
  },
}));
' | target/debug/starstream-native-oracle
```

The native `cells.observations` lists `host:starstream:std/cardano:block-height`, then `host:starstream:std/cardano:current-slot`, then `script:make_context:unit`.
The locked `record-initializers-run-in-declaration-order` query checks the same call order and both reply values in the KRS guest trace.
