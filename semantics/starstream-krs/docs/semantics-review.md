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
| Function visibility | A script can typecheck with a call to a function declared later in the same module. Wasm codegen reports a missing callable in `codegen/forward-function-call`. The pinned compiler also reports a missing callable for the [recursive local binding case](../interpret/kink/source-execution/README.md#tuple-bindings-and-recursive-frames), which has a separate KRS result witness. | The [language spec](../../../docs/language-spec.md#function-visibility) gives functions module-wide visibility. Registering callable identities before lowering bodies would make declaration order immaterial and would also give a route for recursion. |
| Effect handler scope | Typechecking accepts reads and writes of enclosing locals in handlers. Codegen reports an unknown name for both operations because handler lowering constructs a fresh locals map. [Read reproducer](../typecheck/diagnostics-kink/cases/codegen/handler-outer-read.star) · [Write reproducer](../typecheck/diagnostics-kink/cases/codegen/assignment-unknown-name.star) | Decide capture semantics, including whether writes affect the calling frame, and make the static and dynamic behavior agree. |
| Effects across the ABI | `codegen/imported-effect-handler` typechecks with the standard `TokenReleased` effect, then lowering reports an unknown handler. `component/option-effect-return` reaches component encoding with a flattened signature that disagrees with the declared effect result. | Decide which effects, handlers, and signatures are supported across component boundaries and where unsupported forms should be diagnosed. |
| UTXO constructor control | The pinned native checker accepts `resume` in a constructor. Component validation reports a tail-call result type mismatch. The KRS checker rejects the same source. The guest witness confirms that a unit method resumes the continuation saved at an earlier yield. [Native diagnostic](../typecheck/diagnostics-kink/snapshots/diagnostics/component/resume-in-constructor.json) · [KRS witnesses](../typecheck/kink/resume-scope/README.md) | Report the missing suspended continuation at the source boundary in the native compiler. |
| Repeated constructor formals | With an omitted result annotation, the pinned native checker accepts repeated formals and resolves references to the last formal. KRS rejects the repeated name. Both checkers agree on the compound cases with a written unit result or an unknown result type. [Constructor comparison](../typecheck/kink/utxo-constructors/README.md) | Specify whether repeated formals are allowed and which binding a reference selects. |
| UTXO ABI error recovery | A failed implementation leaves its storage scope active in the pinned checker. An unrelated helper can resolve a storage name and skip its E0001 diagnostic. Supplying the missing method brings E0001 back without changing the helper. KRS reports E0001 in both inputs. [Pinned snapshot and KRS witnesses](../typecheck/kink/upstream/diagnostics/utxo-abi-recovery/scope-isolation/README.md) | Restore declaration scope on both success and failure. The original four-diagnostic fixture separately agrees on code order. |
| Repeated UTXO storage names | The pinned parser preserves each storage section in member order. Typechecking accepts fields with the same name and resolves each callable against the fields visible at its declaration. Component validation rejects the repeated field name in the exported storage record. [Resource declaration evidence](../syntax/kink/resource-declarations/README.md) | Decide whether to reject the second declaration during checking or define distinct persistent identities and their ABI names. |
| Script-local UTXO cleanup | A script creates a UTXO, reads two storage fields through methods, and resumes it to retirement. KRS observes return value `12` and a retired instance. The native observer reaches its cleanup check and reports a populated resource table. The equivalent externally driven field and method checks agree. [Ordered storage and cleanup comparison](../interpret/kink/source-execution/README.md#ordered-utxo-storage) | Identify the native table entries that remain after the script and determine their ownership and lifetime. |
| Concrete UTXO method lifetime | A nested helper retires a UTXO. The pinned native runtime reports a dropped context with no registered methods and still completes the owner's subsequent public method call. KRS traps at that call. Three neighboring borrow and branch controls agree. [Locked comparison](../interpret/kink/graph/nested-borrow/README.md) | Bring concrete public method dispatch into agreement with the [documented UTXO lifetime rule](../../../docs/language-spec.md#utxo-methods-and-coroutine-lifetimes). |
| Resource methods and separate contracts | Generic `Token.detach` typechecks, and Wasm generation reports a missing callable. KRS executes that source with a hydrated token, runs the declared callback, and detaches the token. Passing an imported concrete UTXO to a function taking `Utxo` in a separately built contract lacks an upcast in `codegen/cross-contract-upcast`. [Generic detach witness](../interpret/kink/tokens/generic-detach/README.md) | Decide which resource operations and coercions are supported across the host and contract boundaries. |
| ABI name collisions | `component/duplicate-export-name` compiles two distinct Starstream names that both become `foo-bar`. Component metadata validation rejects the duplicate export. | Validate collisions at the WIT naming boundary and attribute the diagnostic to both source declarations. |
| Boolean ordering | The pinned truth table gives true for `false <= false`. Checked source execution now agrees with Wasmtime for all four Boolean operand pairs under each ordering operator and verifies event order across effectful operands. [Truth table](../../../docs/language-spec.md#truth-tables) | [Locked source execution](../interpret/kink/source-execution/kink.lock) |
| Compound script results | Returning `Option<i64>` or `Result<i64, bool>` can typecheck and then panic in [component result storage lowering](../../../starstream-to-wasm/src/component_abi.rs). The diagnostic audit records why the earlier lowering error is unavailable to the user. | Decide the supported result shapes and have the compiler implement their ABI lowering or emit a source diagnostic. |
| Empty aggregate declarations | The native checker and KRS accept the [declarations fixture](../typecheck/kink/fixtures/aggregate-declarations.star). Native component encoding fails with `record type must have at least one field` for `struct Empty {}` and `variant type must have at least one case` for `enum Empty {}`, even if the script never uses the type. An empty payload on a variant with a name works for both tuple and record forms. | Define how unused empty declarations should affect component generation and how any unsupported use should be diagnosed. |
| Token transaction boundary | The native proving harness and interleaver produce token inputs, outputs, and ownership. The public ledger transaction format omits those fields and its proof verifier supplies empty token lists. [Token replay evidence](../integration/kink/token-replay/README.md) · [Ledger verifier](../../../starstream-ledger/src/client/runtime/transaction_proof.rs#L225) | Carry the token statement through the public ledger interface once the native ledger publishes that contract. |
| Unreachable tail after return | Typechecking accepts the program. Native Wasm code generation panics when it tries to emit the tail of a block already terminated by `return`. The KRS result is `42` and the tail division by zero is unreachable. [Paired evidence](../interpret/kink/source-execution/README.md#early-return) | Keep a terminated basic block out of subsequent code generation. |
| Scalar name pattern | Typechecking binds the catch-all name `remaining`. Native Wasm code generation reports `unknown name remaining`. KRS reads the matched value and returns `39`. [Paired evidence](../interpret/kink/source-execution/README.md#scalar-matches) | Install the pattern binding in the code generator's arm-local environment. |
| Empty match after a record-capable expression | Four native cases consume the empty braces as an initializer and then require a separate pair of match-arm braces. KRS parses the same braces as the empty arm list. A grouped integer empty match reaches native exhaustiveness checking. [Parser cases and controls](../syntax/kink/nested-expressions/README.md) | Specify which brace pair belongs to the scrutinee when the record initializer and match arm list are both permitted. |
| ABI narrowing and linear method use | Both checkers reject the original second direct call with the E0049 family, including direct calls in mutually exclusive nested branches. Separate narrowings and grouped receiver calls have locked acceptance controls. Aliases and mixed arity-error precedence remain open. [Original KINK case](../typecheck/kink/upstream/diagnostics/abi-narrowing/README.md) | Specify how the lexical one-call rule applies to aliases and continuation-changing methods. |
| Application event ownership | Moving one event declaration between ABIs changes the namespace of all four native token emissions. The earlier checked graph lost that owner. The checked declaration and guest trace now preserve it, and the original token fixture has an ABI-qualified locked comparison. [Observed event identity](../integration/kink/token-callbacks/event-identity/README.md) | Keep source event ownership in the checked graph and project component spelling at the observation boundary. |
| Unhandled effect and native store reuse | A trapped call leaves one native effect frame. A second call in the same native store is refused even when the observer clears that frame. KRS unwinds its scope and stops the pending invocation sequence. Separate fresh invocations agree. [Host failure comparison](../integration/kink/host-failure/README.md) | Specify host callbacks into active guest frames and decide which observations belong to native store lifetime. |

Library order in component linking was made deterministic during the diagnostic pass. The stable order fixes which dependency an incompatible-library diagnostic names.
The open tooling findings have focused reproducers for [file-backed source inputs](kink-file-backed-source-inputs.md), [contextual `test`](krs-contextual-test-keyword.md), [single-run checker results](krs-run-search-unit-enum.md), [definedness guards](kink-condition-flips-definedness.md), [Boolean guards](kink-condition-flips-boolean-guards.md), [unreduced mutant applications](kink-event-flips-open-application.md), [serial coverage replays](kink-coverage-parallelism.md), [native projected end values](kink-projected-end-values.md), and [grammar ranking edits that change the parsed term](../syntax/kink/nested-expressions/KINK-GRAMMAR-RANKING.md).

### Native declaration recovery panic

The native graph checker panics when a dependency registers a record, then fails to register another declaration's signature, and the importer successfully uses the record.
The locked reproducer pairs the panic at target `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` with an independent KRS witness on the same files. The inventory baseline `80e891c0d21f80b9ed3238650313df4a4cfa03c6` compiler sources also reproduced the panic. [Reproducer and lock](../typecheck/kink/name-resolution/module-signatures/panic/) · [Compiler declaration and body passes](../../../starstream-compiler/src/typecheck/infer.rs#L627)

Run from `semantics/starstream-krs` with the native oracle built.

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle

bun --eval '
const helper = "struct Kept { x: i64 }\nfn broken() -> Missing { 0 }\n";
const main = "contract;\nimport { Kept } from \"./helper.star\";\nscript fn run() -> i64 { let kept = Kept { x: 1 }; kept.x }\n";
const bytes = (source) => ({ $hex: Buffer.from(source).toString("hex") });
console.log(JSON.stringify({
  protocol: "kink-implementation/6",
  inputs: {
    workspace: true, entry_path: "main.star", source: bytes(main),
    fixture_paths: ["helper.star"], fixture_sources: [bytes(helper)],
  },
}));
' | target/debug/starstream-native-oracle --graph-check
```

The observer exits 101 at `starstream-compiler/src/typecheck/infer.rs:733`, where the checker asserts that the typed definitions map is empty after assembling the importer.
The displayed unused entry is the dependency's typed struct `Kept`.
The declaration-error return preserves the dependency's partially registered exports and leaves typed definitions in the inferencer, which is reused by the next module.
KRS preserves the `Kept` binding for the importer, records the dependency's E0011 diagnostic, and retains the successful importer body for recovery. The graph withholds its normal checked artifact after the error.

### Enclosing locals in effect handlers

The pinned source checker accepts the original immutable enclosing read. Its Wasm lowerer reports `unknown name value` at bytes 174–179. The KRS guest executes the same source, returns the captured value, emits `7`, and closes the handler scope. The locked pair records both observations. Separate mutations check the owner activation and forwarding through a nested handler. [Source-derived capture corpus](../interpret/kink/source-handler-capture/README.md)

The same lowering failure also applies to an enclosing handler's explicit argument. The KRS guest binds the argument separately from the inner handler's parameter and emits `14` and `11`. Removing only the capture gives equal native and KRS events `3` and `11`. [Nested handler argument corpus](../interpret/kink/source-handler-capture/nested-formal/README.md)

Native source checking also accepts a mutable read after a subject write, a handler write to an enclosing local, and a nested read before the outer handler returns. Native lowering fails on the enclosing name in all three probes. The cases distinguish registration-time values, copy and write-back, and shared locations. None supplies a native execution result for choosing the mutation semantics. [Static capture cases](../typecheck/kink/upstream/diagnostics/handler-capture/README.md)

### ABI narrowing charged to a shadowed name

The pinned compiler reports E0049 when an inner alias shadows an outer narrowed receiver and calls through another original argument. In the different-ABI case, the diagnostic names ABI `A` at a call resolved to `B::baz`. Renaming only the inner alias makes the pinned compiler accept both programs. The KRS checked witnesses retain each receiver's binding and ABI identity. Two direct calls through the same outer receiver still reject in both checkers. [Original cases and controls](../typecheck/kink/upstream/diagnostics/abi-values/shadowing/README.md)

A separate same-handle control reaches the same checked receiver through two alias spellings. The pin accepts one and emits E0049 for the other. Both checkers accept a single inherited call site or a fresh narrowing in a loop and reject a second direct call site, even in a constant-false loop. These outcomes establish a lexical call-site check. Alias consumption and validity across loop iterations remain open. [ABI usage controls](../typecheck/kink/upstream/diagnostics/abi-values/usage-policy/README.md)

### Native nested Option pattern specialization

The native compiler reproduces this defect candidate at both the inventory baseline
`80e891c0d21f80b9ed3238650313df4a4cfa03c6` and the target
`87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The pinned compiler accepts a parameter annotated `Option<Option<bool>>` and an outer match whose `Some` arm ignores its payload.
The following control binds both payloads and uses the inner one as a Boolean.

```star
script fn run(value: Option<Option<bool>>) -> bool {
    match value {
        Option::None => { false },
        Option::Some(nested) => {
            match nested {
                Option::None => { false },
                Option::Some(flag) => { flag },
            }
        },
    }
}
```

The native checker rejects with `GeneralMismatch` (`E0008`), reporting that `false` has type `bool` and `flag` has type `Option<bool>`.
The KRS checker scratch control completed under exhaustive final search with the outer field bound as `Option<bool>` and the inner field bound as `bool`.
The native pattern checker reads the constructor's parameter and result types directly from the prelude namespace. The prelude records generic parameters on each constructor, and expression lookup freshens them before unification. The pattern lookup is a candidate source of the specialization error. [Native baseline](native-baseline.toml) · [Pattern inference](../../../starstream-compiler/src/typecheck/infer.rs#L1961) · [Prelude constructors](../../../starstream-compiler/src/typecheck/builtins.rs#L218)

### Native code generation for package-qualified runtime calls

At target `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`, the native checker accepts
`runtime context::cardano::blockHeight()` after `import context from starstream:std;`.
Native component compilation reports `no callable found for function 0`.
The same failure occurs for a package-qualified Ledger call with a record argument.

```star
import context from starstream:std;
import { PublicKey } from starstream:std/ledger;
script fn first() {
    runtime context::ledger::assert_transaction_signed_by(PublicKey { dummy: 17 });
}
```

The Ledger compile error reports `no callable found for function 2`. Both KRS
checked artifacts retain their WIT targets. The stage comparison covers name and
type resolution, and the code-generation failures remain open. [WIT package cases](../typecheck/kink/name-resolution/wit-packages/README.md)

### Source spans across the parser boundary

The pinned KRS parser's successful KAST JSON contains the term's constructors and token values without source ranges.
Run `krs parse --package starstream-krs --definition main --output json ../../starstream-to-wasm/tests/inputs/add.star` from this package.
The two occurrences of the identifier `x` are separate nodes with identical token data.
Their source ranges are bytes `14..15` for the parameter and `43..44` for the operand.
Native Starstream's `parse_module` attaches a module identity and source range to its nodes. [Parser fixture](../../../starstream-to-wasm/tests/inputs/add.star) · [Native parser](../../../starstream-compiler/src/parser/mod.rs#L62)

For diagnostics across independently run stages, expose source byte ranges keyed by node identity or path in the returned term and retain that association when exporting an AST cell.
Keep positions in the parse result or a source-map sidecar so the same term can also be compared for syntax independently of source position.

### Disclosure warnings accompany checker errors

The original `warning_and_error_are_both_returned` input reports W0001 for disclosing already-public storage before E0045 rejects a private assignment to that storage.
Both KRS checker entry points retain the warning alongside the rejection.
The locked native peers agree on phase, module, diagnostic order, and the full expression range for W0001.
The E0045 range and the rendered diagnostic text remain open. [Warning corpus](../typecheck/kink/upstream/diagnostics/disclosure-warnings/README.md) · [Primary ranges](../typecheck/kink/upstream/diagnostics/disclosure-warnings/source-labels/README.md) · [Native snapshot](../../../starstream-compiler/src/typecheck/snapshots/starstream_compiler__typecheck__tests__warning_and_error_are_both_returned.snap)

### Module function names in patterns

The pinned native checker reports the enum pattern diagnostic E0025 when a bare binder shares its spelling with a module helper.
KRS binds the name in all four scoped cases, including nested tuple patterns and a match with an enclosing parameter of that name.
The language specification shows unqualified bindings and qualified enum patterns, and bare-name precedence remains implicit.
The corpus records the four differences alongside passing controls for ordinary lexical shadowing and match-arm isolation. [Pattern lookup corpus](../typecheck/kink/name-resolution/pattern-lookup/README.md)

### Checked statements after a control transfer

The original `effect_early_return.star` checked body retains the resolved raise after the protected block's return.
KRS preserves the suffix in the checked artifact and lowers the terminal statement to guest execution.
The complete checked-body comparison passes at the pin, and the embedded test completes without application events in both runtimes. [Original effect bodies](../typecheck/kink/upstream/checked-facts/wasm-complete-effect-bodies/README.md)

### Current resource capability at method entry

The pinned native erased-resource dispatcher resolves a component export.
KRS additionally checks the available methods against the live resource state before entering the member.
Native dispatch should enforce the current advertised capability at the same boundary.
The static policy for aliases across resource transitions and branch joins remains open. [Resource dispatch](../../../starstream-runtime/src/lib.rs#L849) · [Static resource inventory](parity-inventory.toml)

### Failed invocation effect frames

The same host-failure fixture leaves one effect frame at the target revision and zero after the later cleanup change.
The comparison across revisions agrees on invocation outcomes and application event counts in all six runs.
The Store still refuses a follow-up after the test clears the retained frame. [Target-pin observations](../integration/kink/host-failure/README.md)

### Component export spelling collisions

The pinned checker accepts the existing fixture with two ABIs that both define `value` on the same UTXO. Appending an inert `script fn run() -> i64 { 0 }` to exercise the native component produces `duplicate export name m#[method]utxo.value already defined` during Wasm validation. KRS separately indexes both implementation bodies under a shared resource-and-method key. The typed yield handoff under review addresses imported declaration identity and method order. Exposing overlapping method names needs its own execution decision. [Original checker control](../typecheck/kink/upstream/diagnostics/batched/cases/distinct-abi-method-scopes.star)

The pinned native compiler accepts the coordinators `fooBar` and `foo_bar` and emits two core function exports with the spelling `foo-bar`. Its component metadata decoder rejects that spelling with zero source labels. The locked interface plan rejects the same spelling and attributes it to both checked declarations. Byte origins remain unavailable at this boundary. [Component spelling corpus](../typed-ast/kink/component-exports/README.md) · [Interface plan](../typed-ast/kink/component-exports/interface-plan/README.md)

### Imported UTXO declarations with the same name

Two qualified imports can each refer to a declaration named `Counter`. The checked graph preserves the module of each constructor and method. The guest calls both and emits `75`. Pinned native component encoding panics while inserting the second imported interface. The exact original single-owner fixture and two qualified controls agree with native execution. A bare hidden constructor reports its missing namespace before method lookup or call arity. [Qualified UTXO corpus](../interpret/kink/graph/qualified-utxo/README.md) · [Receiver diagnostics](../typecheck/kink/name-resolution/qualified-receiver-diagnostics/README.md)

### Effect handler binder names

A handler written `with Ask(value)` receives the argument in its own `value` binding. The locked control emits the handler value `11` and then the enclosing value `7` in both runtimes. Renaming the effect signature formal from `value` to `input` leaves the KRS events and scope cleanup the same. The pinned native checker accepts the renamed source, and native code generation reports `unknown name value`. Reads and writes of an uncopied enclosing local remain a separate capture decision. [Handler binder corpus](../interpret/kink/handler-binders/README.md)

Capture checks retain the enclosing lexical place, type, visibility, and mutability through static validation. Seven invalid controls agree with the pinned checker. A separate probe confirms that the disclosure error precedes the incompatible type for a private assignment to a public captured local. Two shadowing controls publish a checked graph. Seven well-typed captures have an explicit KRS artifact refusal. The pinned typed AST names the enclosing variable, and native code generation has no corresponding runtime capture. [Handler capture corpus](../typecheck/kink/upstream/diagnostics/handler-capture/README.md)

### Effect signatures across the component boundary

The exact `TokenReleased` handler opens and closes a scope for the imported WIT identity in KRS. The pinned compiler accepts the source but fails during code generation. The original effect returning `Option<i64>` reaches native component validation, where the declared import signature and the core Wasm signature disagree. KRS raises the effect and traps when no handler is active. A separate handled control resumes with `Some(42)` at `Option<i64>` and emits `42`. [Paired effect corpus](../interpret/kink/effect-signatures/README.md)

### Builtin sums at the coordination boundary

At `9a13dc8`, the native runtime classifies `Option<i64>` and `Result<i64, bool>` as builtin sums in a component signature. Same-layout user enums produce generic variants. The KRS checker now preserves these representations in its checked terms. Eleven locked comparisons cover ordered signatures, nested handles, and both representation discriminators. [Signature corpus](../typed-ast/kink/coordination-signatures/README.md)

Both checkers accept an `Option<i64>` return and a same-layout user enum return from either parameter type. Native component lowering panics while storing each declared result type in both same-type and cross-type controls. The KRS guest returns the declared representation and payload on the corresponding checked calls. [Reproducers and saved evidence](../typed-ast/kink/coordination-signatures/IDENTITY-GAP.md) · [Native result storage](../../../starstream-to-wasm/src/component_abi.rs#L300)

### Numeric lexing

The former signed integer scanner rejected compact subtraction such as `7-2` and accepted unary `+1`, which the native parser rejects.
The syntax package now uses unsigned integer tokens for decimal and radix magnitudes. The grammar parses the `-` as subtraction or constructs a negation node according to its position.
The KINK corpus compares nine parser acceptance results and four ASTs against the native parser. It covers compact arithmetic, negative zero, radix literals, and rejection of unary plus and signed patterns. [Lexing corpus](../syntax/kink/lexing/FLOW.toml)

## Semantic coverage still missing

- Source grammar, name resolution, width inference, disclosure, visibility, and static resource capabilities need independent KRS witnesses.
- The canonical evaluator covers a slice of typed scalar operations and control flow. Compound values, loops, and the remaining arithmetic and control rules need compositional checks.
- Resource and host work includes borrowing, tokens, resumable effects, and host rejection and re-entry.
- On the transaction path, a trap ends assembly and the guest retains a diagnostic prefix. The native host still has completed application events in the failed store. Both clients can reload the original inputs from persistent snapshots. [Trap comparison](../integration/kink/handoffs/README.md#guest-invocation-and-ledger-client)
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
