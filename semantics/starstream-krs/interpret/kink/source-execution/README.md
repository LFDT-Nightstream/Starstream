# Checked source execution

These cases send a Starstream source file through the KRS parser and checker into the shared interpreter.
KINK compares the execution outcome and ordered observations with the native compiler and Wasmtime using the same source, entry point, and host replies.
Each generated case records its source path and the original case or regression it covers.
The native oracle was built from the `724d759ccde162a2fe82ea3b77be9f24da3ce729` checkout with the handoff observer changes.
Its upstream baseline is `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

| Obligation | Cases |
| --- | --- |
| `host.block-height` | Direct and wrapped exports in [blockheight.star](../../../../../starstream-to-wasm/tests/inputs/blockheight.star) |
| `execution.short-circuit` | [Boolean operators](../fixtures/execution/short-circuit.star) and [else-if selection](../fixtures/execution/short-circuit-else-if.star) |
| `execution.boolean-order` | [Boolean `<`](../fixtures/execution/less.star), [Boolean `<=`](../fixtures/execution/less-equal.star), [Boolean `>`](../fixtures/execution/greater.star), [Boolean `>=`](../fixtures/execution/greater-equal.star), [integer comparisons](../fixtures/execution/integer-comparisons.star), and [ordered operands](../fixtures/execution/ordering-operand-order.star) |
| `execution.scope-loop` | [Loop scope and outer assignment](../fixtures/execution/while-scope.star) |
| `execution.variant-payload` | [Named record payload and unit variant arms](../fixtures/control-flow/match-named-variant.star) |
| `execution.trap-storage` | [Overflow in a resumed UTXO](../fixtures/execution/resume-storage-trap.star) |
| `execution.composed-typed-operations` | [Native record parameter](../../../../../starstream-to-wasm/tests/inputs/struct_param.star), [conditional field selection](../fixtures/values/record-field-selection.star), [nested record selection](../fixtures/values/nominal-record-member.star), [tuple destructuring](../fixtures/control-flow/destructures-irrefutable-tuple.star), [tuple arguments and results](../fixtures/execution/tuple-script-boundary.star), and [recursive local bindings](../fixtures/execution/recursive-local-call.star) |
| `embedded-test-single-file` | [Ordinary script invocation in a file containing a trapping test](../fixtures/execution/test-declarations/with-test.star) |
| `aggregate-declarations` | [Ordinary script invocation in a file with record and enum declarations](../fixtures/execution/aggregate-declarations.star) |

From the Starstream KRS workspace, run `bun interpret/kink/source-execution/generate.ts` using the configured `KRS`.
Pass case IDs to the generator to regenerate a subset.
With the native oracle built, run `bun progress.ts run interpret interpret/kink/source-execution compare --locked`.
Run `"$KRS" kink query --corpus interpret/kink/source-execution --locked` to check the result and event-order patterns.

### Named variants

The original `total(true)` and `total(false)` invocations return `42` from the invoice payload and `0` from the waived arm in both KRS and Wasmtime.
The checker orders the invoice fields according to the declaration and resolves their arm-local slots.
The interpreter evaluates the subject once, selects the matching constructor, and binds the payload before executing the arm.
The two results also passed a scoped Wasmtime run from the exact `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` source checkout. [Locked cases](kink.lock)

### Ordering comparisons

The ordering cases build a checked module graph and require the same result as the native module-graph oracle.
The four existing Boolean fixtures exercise every operand pair, including `false <= false`.
The operand-order fixture emits events numbered 1 through 8 across the left and right operands of all four operators. It also checks signed `i8` order across zero and unsigned `u64` order across the high bit.
The locked KINK queries check each result and the ordered event list. [Ordering patterns](ORDERING.toml)

The [native test](native-ordering.rs) independently checks the same return values and event order on the pinned `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` checkout.
Copy it to `starstream-runtime/tests/semantics_ordering.rs` in that checkout, then run the scoped test with `STARSTREAM_ORDERING_FIXTURES` set to the absolute path of this workspace's `interpret/kink/fixtures/execution` directory.

```sh
cargo test --locked --release -p starstream-runtime --test semantics_ordering -- --exact scalar_ordering --nocapture
```

The ordering hill-climb selects the original six case documents and an equality control with two equal signed i64 values and two equal u64 values above the signed maximum. [Manifest](ordering-hill-climb/FLOW.toml) · [Equality control](../fixtures/execution/ordering-integer-equality.star)
The integer mutations change direction or treatment of equality. The Boolean mutations reverse ordering or make an inclusive operator strict. [Mutation list](ordering-hill-climb/MUTATIONS.toml)
The effectful case also checks that calls observe their left and right operands in order.
All seven programs are comparable. All eight ordering equations fired, three patterns hit, and all ten authored mutations were killed. The equality case killed both mutations that made strict integer comparisons inclusive. [Coverage summary](ordering-hill-climb/evidence.toml) · [Pattern and mutation lock](ordering-hill-climb/kink.lock)

Run the focused campaign from `semantics/starstream-krs`.

```sh
bun interpret/kink/source-execution/generate.ts ordering-integer-comparisons ordering-integer-equality ordering-operand-order \
  ordering-less ordering-less-equal ordering-greater ordering-greater-equal
leaf=interpret/kink/source-execution/ordering-hill-climb
"$KRS" kink coverage --corpus "$leaf" --tier 1 --output json
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --locked --jobs 2 --compile-workers 2
```

## Scoped blocks

The checker plans a nonempty block in its own lexical scope. It infers the block's tail type and checks an explicit return against the enclosing callable. The checked graph ships a block value, which the interpreter already uses for match expressions. A block in statement position evaluates before execution continues with the following statement. [Checker rules](../../../typecheck/src/plan.rs) · [Source fixture](../fixtures/execution/scoped-block-values.star)

The scoped execution cases observe five returns. An assigned outer local remains visible after an initializer block, both branches evaluate their own locals, a semicolonless block applies its assignment, and a nested explicit return supplies the callable result. A fresh native run at `87d5d7ad` returned `15`, `13`, `10`, `3`, and `31` for the same source and inputs. [Execution lock](scoped-blocks/kink.lock)

A semicolonless match uses the same plan as an expression statement with a semicolon. The scrutinee's increment occurs once, and the chosen arm updates the enclosing local before the next statement reads it. An explicit return from an arm bypasses the next statement. A fresh pinned native run returned `12`, `22`, `27`, and `4` for these four controls. [Match statement source](../fixtures/execution/match-statements.star) · [Execution lock](scoped-blocks/kink.lock)

The checker compares two accepted sources and five refusals. Native reports `E0001` when a block, branch or match-arm local escapes and `E0009` when a nested explicit return has the wrong callable result type. [Checker manifest](../../../typecheck/kink/scoped-blocks/FLOW.toml) · [Checker lock](../../../typecheck/kink/scoped-blocks/kink.lock)

Tier-one coverage fired all five scoped planning rules. Both patterns hit, including the checked artifact's match body before the continuation. The statement cases killed mutations that skip the scoped block or the match. All four authored mutations were killed. [Checker coverage](../../../typecheck/kink/scoped-blocks/evidence.toml)

```sh
bun interpret/kink/source-execution/generate.ts scoped-block-{local-value,branch-yes,branch-no,statement-scope,explicit-return}
bun interpret/kink/source-execution/generate.ts scoped-block-match-{update-yes,update-no,return,continue}
"$KRS" kink compare --corpus interpret/kink/source-execution/scoped-blocks --locked --jobs 1
"$KRS" kink compare --corpus typecheck/kink/scoped-blocks --locked --jobs 1
```

### Trap across a resumed UTXO

The original resume-overflow source passes through the same checked module graph used by the guest.
The native and KRS invocations both trap.
The pinned Starstream checkout `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` also traps when the scoped native runtime invokes the same original source.
The KRS query checks that the failed addition never stores a value and that the private diagnostic instance still contains `count = 3` from before suspension.
The transaction handoff separately exercises event buffering and persistent input lookup. [Trap pattern](TRAPS.toml) · [Transaction handoff](../../../integration/kink/handoffs/README.md#guest-invocation-and-ledger-client)

### Record field selection

The original `struct_param.star` script reads two fields and multiplies them to return `42`.
The conditional fixture reads a Boolean field and returns `42` or `0`, and the nested field fixture returns `42` after reading through two record values.
The checker resolves each named field against its declared position and publishes its type and index.
The interpreter evaluates the record operand once before selecting the indexed value.
Wasmtime reference arguments use the ordered names and types from their declared component records. [Locked comparisons](kink.lock)

### Tuple bindings and recursive frames

The original tuple-destructuring program returns `42` in both implementations. The tuple boundary cases also compare reordered arguments and nested tuple results with explicit scalar widths.
The checker allocates slots for the pattern and publishes typed member projections. The interpreter evaluates the initializer once and reads its members from the saved value.

The recursive source destructures a tuple in each call and returns `21` for input `6`. The KRS query checks this result independently. The pinned compiler accepts the source through typechecking and reports `no callable found for function 4` at code generation. [Recursive query](LOCAL-CALLS.toml) · [Native diagnostic snapshot](snapshots/native-recursive-codegen/generated/recursive-local-call.toml.json) · [Locked comparisons](kink.lock)

### Module-wide function visibility

The original diagnostic program calls `later` before its declaration and returns `3` in KRS. The pinned compiler accepts the program through typechecking and reports `no callable found for function 5` in code generation. This fixture tests the declaration order separately from recursion. [Source](../../../typecheck/diagnostics-kink/cases/codegen/forward-function-call.star) · [Local call queries](LOCAL-CALLS.toml) · [Native diagnostic snapshot](snapshots/native-forward-codegen/generated/forward-function-call.toml.json)

### Scalar matches

The checker validates literal ranges, exhaustiveness, and arm reachability. The checked artifact assigns the subject to one slot and uses that value for ordered comparisons and any name binding. The original unsigned match returns `39` in KRS. The pinned native compiler reports `unknown name remaining` at code generation. The Boolean cases each emit one event while evaluating the scrutinee and agree with native results for both inputs. The unit case returns `7` in both implementations. [Original source](../fixtures/execution/scalar-pattern-binding.star) · [Locked comparisons and queries](kink.lock)

### Early return

The checker validates the tail after `return` and publishes it as an unreachable suffix. The canonical interpreter returns `42` for input `41` without evaluating the division in the tail. The pinned native compiler accepts the source through typechecking and fails during code generation. [Source](../fixtures/execution/return-unreachable-tail.star) · [KRS query](RETURNS.toml) · [Native diagnostic snapshot](snapshots/native-return-codegen/generated/return-unreachable-tail.toml.json)

### Ordered UTXO storage

The original interleaved storage source and driver actions also run on the checked module graph. KRS and Wasmtime agree on both initialized fields and the method results after construction. [Original source and actions](../../../integration/kink/ordered-utxo/FLOW.toml) · [Locked checked-graph comparison](kink.lock)

A separate script constructs and reads a local UTXO, then resumes it to retirement. The KRS guest returns `12` and exposes the resource as retired. The native graph observer reports `runtime resource table is populated` at its cleanup check. The manifest reports this outstanding script-local comparison separately. [Script source](../fixtures/execution/ordered-utxo-storage.star) · [Cleanup projection](FLOW.toml)
