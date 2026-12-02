# Starstream semantics review

## What the evidence supports

The canonical machine has a locked execution corpus against Wasmtime and separate expected-outcome patterns. The corpus exercises typed arithmetic and branches, scoped calls, and two-instance UTXO lifecycles. [Execution flow](../integration/kink/FLOW.toml) · [Expected observations](../integration/kink/PATTERNS.toml)
The former execution definition matched 546 cases, including 13 parser rejection comparisons and 13 normalized compiler rejection comparisons. [Archived verdicts](legacy-execution.lock) · [Historical assertion map](upstream-assertions.toml)
The compiler diagnostics flow records 105 native snapshots. Source rules and the language specification are the basis for deciding whether a native outcome is intended. [Diagnostic flow](../typecheck/diagnostics-kink/FLOW.toml)

## Mixed integer and Boolean arithmetic regression

Before the fix, a focused KINK comparison reproduced four arithmetic differences outside the original locked corpus. The first reproducer used this script.

```star
script fn run(value: u8, increment: bool) -> u8 {
    if (increment) { value + 1 } else { value }
}
```

In wrapping mode, invoke it with `[255, true]`. Repeat with both `u8` annotations changed to `u32` and use `[4294967295, true]`.
In checked mode, use the same inputs and change the selected expression to `(value + 1) - 1`.

| Case | Original KRS | Wasmtime |
| --- | --- | --- |
| `u8`, wrapping addition | `u8:256` | `u8:0` |
| `u32`, wrapping addition | `u32:4294967296` | `u32:0` |
| `u8`, checked intermediate overflow | `u8:255` | Trap |
| `u32`, checked intermediate overflow | `u32:4294967295` | Trap |

The former model used an entry rule specialized for homogeneous parameters and missed mixed signatures. The canonical evaluator carries the width at each arithmetic operation and propagates a checked intermediate overflow before evaluating the enclosing operation. [u8 fixture](../interpret/kink/fixtures/arithmetic/mixed-u8-and-bool-arithmetic.star) · [u32 fixture](../interpret/kink/fixtures/arithmetic/mixed-u32-and-bool-arithmetic.star)

The canonical frontend and the compiler reject the following conditional because its return-only branch has unit as its block type and its other branch has a `u8` tail.

```star
script fn run(value: u8, increment: bool) -> u8 {
    if (increment) { return value + 1; } else { value }
}
```

## Review findings

The case IDs below refer to the [native compiler diagnostic flow](../typecheck/diagnostics-kink/FLOW.toml) unless otherwise indicated. This flow provides small reproductions through the normal compiler pipeline.

| Area | Observed behavior | Review question |
| --- | --- | --- |
| Function visibility | A script can typecheck with a call to a function declared later in the same module. Wasm codegen reports a missing callable in `codegen/forward-function-call`. | The [language spec](../../../docs/language-spec.md#function-visibility) gives functions module-wide visibility. Registering callable identities before lowering bodies would make declaration order immaterial and would also give a route for recursion. |
| Effect handler scope | A handler can typecheck when assigning to an enclosing local. Codegen reports an unknown name in `codegen/assignment-unknown-name`. The [handler lowering](../../../starstream-to-wasm/src/lib.rs) constructs a fresh locals map and currently has a TODO for access to enclosing locals and globals. | Decide capture semantics, including whether writes affect the calling frame, and make the static and dynamic behavior agree. |
| Effects across the ABI | `codegen/imported-effect-handler` typechecks with the standard `TokenReleased` effect, then lowering reports an unknown handler. `component/option-effect-return` reaches component encoding with a flattened signature that disagrees with the declared effect result. | Decide which effects, handlers, and signatures are supported across component boundaries and where unsupported forms should be diagnosed. |
| UTXO constructor control | `component/resume-in-constructor` accepts `resume` inside a constructor during typechecking. Component validation later reports a tail-call result type mismatch. | Specify where a saved continuation must exist and whether `resume` can appear in a constructor at all. A constructor starts an execution, while resumption uses a continuation saved at a prior yield. |
| Resource methods and separate contracts | Generic `Token.detach` typechecks but lacks a callable in `codegen/generic-token-detach`. Passing an imported concrete UTXO to a function taking `Utxo` in a separately built contract lacks an upcast in `codegen/cross-contract-upcast`. | Decide which resource operations and coercions are supported across the host and contract boundaries. |
| ABI name collisions | `component/duplicate-export-name` compiles two distinct Starstream names that both become `foo-bar`. Component metadata validation rejects the duplicate export. | Validate collisions at the WIT naming boundary and attribute the diagnostic to both source declarations. |
| Boolean ordering | In the [truth table](../../../docs/language-spec.md#truth-tables), the `false, false` row gives false for `<=`. KRS uses ordinary Boolean ordering and the Wasm compiler lowers it to unsigned less-than-or-equal. | Correct the table to say `false <= false` is true. |
| Compound script results | Returning `Option<i64>` or `Result<i64, bool>` can typecheck and then panic in [component result storage lowering](../../../starstream-to-wasm/src/component_abi.rs). The diagnostic audit records why the earlier lowering error is unavailable to the user. | Decide the supported result shapes and have the compiler implement their ABI lowering or emit a source diagnostic. |
| Unreachable tail after return | Typechecking accepts the program. Native Wasm code generation panics when it tries to emit the tail of a block already terminated by `return`. The KRS result is `42` and the tail division by zero is unreachable. [Case](../interpret/kink/fixtures/execution/return-unreachable-tail.star) · [Native snapshot](../integration/kink/snapshots/native-defect/native-defect-return-unreachable-tail.json) | Keep a terminated basic block out of subsequent code generation. |
| Scalar name pattern | Typechecking binds the catch-all name `remaining`. Native Wasm code generation reports `unknown name remaining`; KRS reads the matched value and returns `39`. [Case](../interpret/kink/fixtures/execution/scalar-pattern-binding.star) · [Native snapshot](../integration/kink/snapshots/native-defect/native-defect-scalar-pattern-binding.json) | Install the pattern binding in the code generator's arm-local environment. |

Library order in component linking was made deterministic during the diagnostic pass. The stable order fixes which dependency an incompatible-library diagnostic names.
The open tooling findings have focused reproducers for [file-backed source inputs](kink-file-backed-source-inputs.md), [contextual `test`](krs-contextual-test-keyword.md), [definedness guards](kink-condition-flips-definedness.md), [Boolean guards](kink-condition-flips-boolean-guards.md), [unreduced mutant applications](kink-event-flips-open-application.md), and [serial coverage replays](kink-coverage-parallelism.md).

### Source spans across the parser boundary

The pinned KRS parser's successful KAST JSON contains the term's constructors and token values without source ranges.
Run `krs parse --package starstream-krs --definition main --output json ../../starstream-to-wasm/tests/inputs/add.star` from this package.
The two occurrences of the identifier `x` are separate nodes with identical token data.
Their source ranges are bytes `14..15` for the parameter and `43..44` for the operand.
Native Starstream's `parse_module` attaches a module identity and source range to its nodes. [Parser fixture](../../../starstream-to-wasm/tests/inputs/add.star) · [Native parser](../../../starstream-compiler/src/parser/mod.rs#L62)

For diagnostics across independently run stages, expose source byte ranges keyed by node identity or path in the returned term and retain that association when exporting an AST cell.
Keep positions in the parse result or a source-map sidecar so the same term can also be compared for syntax independently of source position.

### Numeric lexing

K's built-in `Int` scanner matches an optional sign and chooses tokens before consulting the source grammar.
On `7-2`, it emits `7` followed by `-2`. KRS rejects the resulting stream, while the native compiler and Wasmtime return `5`.
At the beginning of an expression, the same scanner admits `+1` as an integer. KRS accepts the script, while the native parser rejects its leading plus. [Compact subtraction](../syntax/kink/fixtures/compact-subtract.star) · [Leading plus](../syntax/kink/fixtures/leading-plus-literal.star)

KRS needs a way to use an unsigned magnitude token in the program grammar while retaining signed `Int` notation in generated rules and typed data.
Acceptance for that change should include compact and spaced binary operators, direct and parenthesized negation, unsigned negative zero, and source rejection of unary plus.

## Semantic coverage still missing

- Source grammar, name resolution, width inference, disclosure, visibility, and static resource capabilities need independent KRS witnesses.
- The canonical evaluator covers a slice of typed scalar operations and control flow. Compound values, loops, and the remaining arithmetic and control rules need compositional checks.
- Resource and host work includes borrowing, tokens, resumable effects, host rejection and re-entry, and state after failure.
- Modules and ABI work includes linked contracts, arbitrary declared interfaces, and compound values at the component boundary. Persistent ownership, transaction commitment, and proofs belong to the ledger design.

## Machine layout

The former machine placed 63 cells at the root and combined evaluation state with source loading, host fixtures, and projected output.
The canonical machine gives the execution frame, resource store, and driver separate ownership.

| State | What it owns |
| --- | --- |
| Program image | Resolved modules, function and resource definitions, stable IDs, and the type and capability information checked before execution. The image is shared and immutable during a run. |
| Execution | The computation and call frames, lexical environment and store, active effect handlers, and current result. Arithmetic dispatches on elaborated width and overflow mode in one evaluator. |
| Resources | A map keyed by opaque, run-local resource identity. Each instance carries its declared type, storage, and lifecycle. A suspended UTXO carries its own saved continuation and yield point. Available methods come from that yield point and its public methods. The lifetime of the handle and the lifetime of the coroutine remain distinct wherever the language makes that distinction. |
| Host boundary | Typed calls, replies, and events. A test host supplies deterministic data and resource operations. The ledger can supply an implementation of the same boundary once its identity and ownership rules are specified. |
| Driver and observations | Typed actions such as call export, construct, invoke method, save, reload, and inspect. Corpus cases supply these actions directly. Export counts, WIT encodings, replay comparisons, and formatted outcomes are derived at the observation boundary. Native resource-table cleanup remains an oracle assertion. |

Source elaboration resolves names, widths, return types, and static capabilities before the evaluator runs. The first source cases verify scalar parameter binding and typed arithmetic through the same machine that accepts authored images. Their rejection cases cover a missing condition delimiter, an unbound identifier, a non-Boolean condition, and a literal outside its declared width. General declarations and capabilities still need independent source evidence. [Source rules](../integration/src/source.rs) · [Execution flow](../integration/kink/FLOW.toml)
The scalar frontend resolves each let declaration to a slot and checks its initializer in the preceding scope. Each branch opens a child scope. Type constraints propagate between references, assignments, and initializers before the frontend chooses defaults and validates literal bounds. Grouping is retained through that check so `-128` is accepted as an `i8` literal and `-(128)` is rejected. The resolved image carries slots and operation widths into the existing evaluator. [Lexical elaboration](../integration/src/source/elaborate.rs) · [Type constraints](../typecheck/src/types.rs)
Explicit returns use the function result type. The static checker checks block tails and whether a `let … else` fallback exits. A tail match saves its subject in a local slot and tests arms in source order. These constructs lower to the evaluator's existing local, branch, and return instructions. [Control elaboration](../integration/src/source/control.rs)
The type solver unifies a tuple by arity and member, and integer defaults apply after the surrounding constraints are solved. The evaluator constructs the complete value from its members before a nested binding projects them. Unit shares the ordinary value and return paths. The corpus compares tuple construction, destructuring, and nested arguments and results at the Wasm component boundary. Source tuple annotations have their own grammar and lower to the image's structural type. [Structural type solver](../typecheck/src/types.rs) · [Tuple elaboration](../integration/src/source/product.rs) · [Tuple boundary fixture](../interpret/kink/fixtures/execution/tuple-script-boundary.star)
A host primitive such as a hash receives a typed request. The same generic resource rules then read and write the instance's storage. The import contract specifies the result and effects of the host operation.

Nested cells group the resource map and driver state. The program image carries resolved instructions. Active calls refer to UTXOs by identity. The resource map owns each instance's storage and saved activation. The driver resolves handles, saves snapshots, and records observations. [Machine](../integration/src/lib.rs) · [Image](../interpret/src/image.rs) · [Runtime](../interpret/src/runtime.rs) · [Driver](../integration/src/testing/driver.rs)
The paired [execution flow](../integration/kink/FLOW.toml) tests two instances of one declaration, with different storage and captured arguments. It exercises yielded method availability, isolation when a sibling retires, and replay from both yield points into a fresh native store. Two cases exercise behavior from the original corpus. The public method produces 15 in storage at the first yield, and constructor reads before the first write observe zero in declared fields.
The [native adapter](../integration/src/bin/starstream-native-oracle/execution.rs) creates a separate component instance for each UTXO in the shared store, as the [native coordination path](../../../starstream-runtime/src/lib.rs) does. Reload uses a fresh store, supplies the exact Wasm storage record, including spilled continuation fields, and restores the advertised methods to the host context as the [ledger client](../../../starstream-ledger/src/client/runtime/mod.rs) does. The adapter verifies distinct live native handles in the shared store before assigning driver identities. Storage readings use source names, with ABI spelling resolved by the adapter. Normal completion checks resource-table and stack cleanup.

The corpus runs checked and wrapping arithmetic from source at all eight widths and supplies authored images for the lifecycle and shared-frame cases. Wasmtime runs independently compiled source for both kinds of case. Current cases compare signed floor and unsigned truncating division and remainder, signed minimum literals, and traps in discarded expressions. The typed images also exercise mutation of local slots, branch selection, calls, suspension, retirement, and replay. The driver stops on an arithmetic trap and compares the observations recorded before it. [Integer rules](../interpret/src/integer.rs) · [Integer expectations](../integration/kink/INTEGER-PATTERNS.toml)
File-backed source loading belongs at the driver boundary. The [KINK source-input report](kink-file-backed-source-inputs.md) explains the duplicated source binding in the original corpus.

## Dependency order and parity measurement

Scripts, helpers, and UTXO methods share one evaluator. The same fixture calls a helper from a script and a method and observes caller locals, branch outcomes, and UTXO storage.
The canonical execution flow replaced the superseded evaluator. Existing source programs and assertions can supply witnesses where they express a meaningful obligation. Deferred behavior stays visible in the inventory.
Source elaboration and module and ABI work can start after the machine boundary. Broader host and resource coverage uses both the lifecycle rules and the shared evaluator. [Roadmap](semantics-roadmap.toml) · [Parity inventory](parity-inventory.toml)

KINK trace observations use rule labels and observable multiplicity-one leaves. The execution corpus compares an ordered list of observations collected at the relevant driver actions. Each reading records a script or method result, one named storage field and its lifecycle, or the availability of one method.
The [native host interface](../../../starstream-runtime/src/lib.rs) can reject requests and invoke guest callbacks, which may re-enter execution. Exercise those cases before treating a single request and reply as a complete host model.
Count progress by verified obligation IDs at pinned revisions. Record mismatches, missing evidence, timeouts, native defects, and specification questions explicitly. Report native diagnostic snapshots and independent KRS source and runtime agreement as distinct measurements.
