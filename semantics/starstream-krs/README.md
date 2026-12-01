# Starstream KRS semantics

This package defines an executable fragment of Starstream in Rust using KRS.
KINK builds the `main` definition, parses the corpus's `.star` files with its grammar, and searches for programs that distinguish the definition from mutations of its rules.
The language rules come from the [Starstream specification](../../docs/language-spec.md#expressions).

## Scope

Each case invokes one coordination script, one test, or one exported UTXO constructor, or inspects a declaration-only component.
The source may start with `contract;`.

- A script can return a Boolean, an integer, or unit.
  The grammar covers Boolean literals, decimal, hexadecimal, octal, and binary integers, parentheses, checked `i64` addition, subtraction, multiplication and negation, floored division and remainder, comparison and equality, Boolean negation and short-circuit operators, conditional expressions with optional `else if` and `else`, and `error`.
  Scripts bind scalar parameters from positional KINK inputs.
  A script can accept a named record with scalar and composed fields and read those fields by name.
  In `inputs.arguments`, a record argument uses `{ RecordValue = { fields = { amount = 6, price = -7 } } }`, with keys using the WIT field names.
  Enum declarations include payload-free cases, single positional payloads, and named-field payloads.
  Private functions can pass and return pairs, options, and results.
  A `match` expression chooses the first matching arm and scopes its bindings to that arm.
  Patterns cover integer and Boolean literals, wildcards, pairs, and nested variants.
  A `let … else` block can bind a variant payload or return a fallback expression.
  An optional argument uses `{ VariantValue = { ty = "Option", case = "Some", payload = -5 } }` for a present value and `{ VariantValue = { ty = "Option", case = "None", payload = "Unit" } }` for an absent one.
  A result argument uses the same `VariantValue` representation with type `"Result"` and case `"Ok"` or `"Err"`.
  A pair argument uses `{ TupleValue = { left = 22, right = true } }` and either member may itself be a pair.
  Blocks support expression statements, `let` and `let mut` bindings, local assignment, and `while` loops.
  Local annotations cover `bool`, `i32`, `i64`, `u8`, and `u16`, including range checks for integer initializers and updates to annotated slots.
  Lexical scopes restore shadowed bindings while preserving writes to outer variables.
  An evaluated error discards the pending computation.
- A coroutine program declares one UTXO with a parameterless constructor and a public method whose body is `resume;`.
  The constructor can read and write declared `i64` storage fields and suspend with `yield();`.
  Each yield saves the remaining body, and each resume continues with the same storage.
  The script binds the constructor's handle, can call the method repeatedly, and returns.
  The final configuration distinguishes a live UTXO and its continuation, a consumed UTXO, and a call on a consumed handle.
  A named test can also bind a constructor's handle, call its scalar public method with an argument, and resume the saved constructor more than once.
  Public method calls use fresh locals and retain updates to UTXO storage.
  A scalar public method can still access storage after its constructor returns, and a further resume produces a spent-handle outcome.
  Constructor selection and terminal `if` branches preserve yield numbers assigned in source order.
  Runtime evaluation of `disclose` returns the value of its operand.
  See [UTXO methods and coroutine lifetimes](../../docs/language-spec.md#utxo-methods-and-coroutine-lifetimes).
- A case can select a constructor in a standalone UTXO declaration via `inputs.constructor_entry`.
  An ABI-yielding constructor can take an `i32` argument from `inputs.arguments`.
  A case can call its yielded, parameterless ABI method via `inputs.method_entry`.
  Resuming clears the active methods, and the next yield registers the methods available at that point.
  Each invocation starts with zero-initialized `i64` storage.
  The suspension index counts yield sites across the constructors in source order.
  A constructor without storage can run a block that emits events or calls a private parameterless function.
  A non-suspending constructor consumes the UTXO on completion.
  A declaration-only case can compare a UTXO export without instantiating a UTXO.
  `inputs.inspect_module = true` compares the script signatures that borrow generic or concrete UTXO resources.
  The Score fixture models one UTXO with `u64` storage, assignment methods, suspension, and a method that emits a result and resumes the constructor.
- A contract can use one named import from a relative `.star` path.
  The helper can be a parameterless exported script, a private scalar function with parameters, or a UTXO with a parameterless constructor and a scalar public method.
  The chain `Type::constructor().method()` runs the method in a fresh scope after the constructor yields.
  Named lookup can scan a dependency with several private function declarations.
  Calls evaluate arguments in caller scope and bind them in the helper's own scope.
  A dependency that declares `contract;` is linked as an external component.
  The entry can separately select its anonymous test with `inputs.script_entry = "$anonymous_test"`.
  A named test is selected by its `starstream:test:` export ID.
- An event ABI can declare an event with no parameters or with `bool`, `i32`, `i64`, `u8`, and `u32` parameters.
  Emission evaluates each argument from left to right before recording the complete payload under its ABI and event names.
  A trap during argument evaluation preserves earlier emissions and leaves the current event unrecorded.
- A `try` block can handle a unit effect or an effect with one `u32` input and result. A handler can re-raise to an outer handler, including across a UTXO method call.
  An explicit unit return unwinds its active `try` blocks. An effect with no matching handler ends with an `unhandled-effect` outcome.
- A module can import `blockHeight` from `starstream:std/cardano`, call it in a script, and call a named script from another script in the module.
  The corpus uses the Starstream runtime test host with height zero and observes each host invocation.
- Token programs can mint, burn, and move a token between suspended UTXOs.
  The KRS model and Wasmtime test host each assign run-local IDs in creation order.
  The projection compares operations in order, final token holders and storage, and the state of each output when a script produces multiple UTXOs.
  Attachment tracking follows the design of the fetched ledger token branch at the test-host boundary.

The corpus assumes well-typed names, calls, and assignments.
Parameterized integer scripts with homogeneous signatures cover all eight integer widths in checked and wrapping mode.
The cases compare signed floor division, unsigned truncating division, remainder, negation, minimum literals, and arithmetic whose result is discarded.
Selected checked local bindings, parameterized effects, Score operations, and the hash-preimage fixture also exercise unsigned arithmetic.
Internal functions can return pairs and variant values.
The corpus exercises selected match and destructuring patterns, single ABI yields, and a single import per entry.
The pattern cases include irrefutable tuple bindings, unit patterns, and integer literal matches and let-else.
The return cases cover conditional branches, match arms, scoped blocks, and a return from a private function used as an operand in its caller.
General Starstream typechecking and component-valued script results remain outside the definition.
The resource observations come from the Starstream test host.
Ledger transaction execution and proving remain outside the corpus.
The model also checks selected compile-time errors.
It checks direct `u8` return literals, a bare unbound name in a parameterless entry script, and the Wasm limit of 16 flat parameters for a scalar script in an imported helper module.
For standalone scripts it also checks literal ranges and unsigned negation in typed local initializers and direct results.
It also checks a direct call that passes an integer literal to a Boolean parameter in a dependency.
For declaration-only UTXOs implementing a parameterless ABI method, it checks method names, arity, and unit or `i32` result types.
It records one diagnostic per failing implementation in source order.
The Rust integration tests pass the source cases through the repository's Starstream parser and typechecker and check the parse negatives with the same parser.

## Compare with Starstream

The required KINK `execution` projection compares the observable outcome, UTXO yield index, active methods and storage, export counts, resolved external contracts, record and variant schemas, inspected resource signatures, and ordered events with their typed payloads.
Schemas and inspected script signatures come from the compiler's binary WIT metadata. The projection preserves declaration order and WIT names.
The block-height observation counts calls made to the Wasmtime test host during script execution.
For modeled rejections it compares the compiler phase, whether the error originates in the entry or dependency, and the diagnostic class.
For multiple errors, the projection compares the ordered sequence of diagnostics joined by `|`.
For the multifile type and Wasm code generation rejections, it includes the dependency's relative path and the source text selected by the primary label or compiler span.
The native adapter records the compiler's original message alongside that comparison.
The storage projection uses field positions in declaration order.
Trapping executions leave no storage in the projection.
The native adapter receives the source from KINK and runs Starstream's parser, typechecker, Wasm compiler, and Wasmtime runtime.
It returns a parser or compiler rejection, a scalar return value, a trap, or a UTXO lifetime outcome.
The suspended yield index comes from the native component's saved continuation.

The corpus uses paths relative to the repository root so it can run upstream fixtures directly.
The Wasm snapshot suite contains [40 standalone fixtures](../../starstream-to-wasm/tests/inputs/) and [8 multifile scenarios](../../starstream-to-wasm/tests/multifile/).
The upstream suites check expected compiler diagnostics and generated Wasm alongside runtime results for declared tests.
The differential corpus includes **all 40 standalone fixtures** and **all 8 multifile scenarios**.
The [upstream integration assertion map](docs/upstream-assertions.toml) links the assertions in 80 Wasm integration tests and seven runtime tests to their corpus evidence.
It records the argument matrices, diagnostic locations, and resource transitions exercised by each test.
The [coverage audit](docs/open-coverage-audit.toml) records witnesses and dispositions against the original list of 295 open obligations.
The [condition-flip report](docs/kink-condition-flips-definedness.md) gives reproducers for two additionally refused mutants.
[`if_expression.star`](../../starstream-to-wasm/tests/inputs/if_expression.star) checks that an `else if` chain returns `2` as an `i64`.
[`empty.star`](../../starstream-to-wasm/tests/inputs/empty.star), [`if_elseif_else.star`](../../starstream-to-wasm/tests/inputs/if_elseif_else.star), and [`while_simple.star`](../../starstream-to-wasm/tests/inputs/while_simple.star) check unit completion for an empty script, statement branches, and a loop with assignment.
[`add.star`](../../starstream-to-wasm/tests/inputs/add.star) checks a mixed-sign sum and an overflow trap.
[`error.star`](../../starstream-to-wasm/tests/inputs/error.star) checks unit completion below the threshold and a trap at the threshold.
[`utxo_storage.star`](../../starstream-to-wasm/tests/inputs/utxo_storage.star) runs both exported constructors and compares the two-field storage record after each returns.
[`utxo_storage_err.star`](../../starstream-to-wasm/tests/inputs/utxo_storage_err.star) checks the type error for reading UTXO storage from an unrelated entry script.
[`utxo_nothing.star`](../../starstream-to-wasm/tests/inputs/utxo_nothing.star) checks that an empty declaration exports one UTXO type.
[`events.star`](../../starstream-to-wasm/tests/inputs/events.star) runs the unit script and both named tests, including a test that calls the script, and compares both `i32` arguments of each emitted event.
[`utxo_main_fn.star`](../../starstream-to-wasm/tests/inputs/utxo_main_fn.star) and [`utxo_fn.star`](../../starstream-to-wasm/tests/inputs/utxo_fn.star) run constructors that emit the same event directly and through a private function, respectively.
Both consume their UTXO on completion.
A metadata-only case for `utxo_fn.star` checks its exports and empty event log.
[`yield.star`](../../starstream-to-wasm/tests/inputs/yield.star) checks constructor arguments, method registration at `yield(Foo)`, and consumption after calling `foo`.
A local case resumes from an explicit ABI yield into a plain yield and checks that the ABI method is inactive at the second suspension.
[`utxo_public.star`](../../starstream-to-wasm/tests/inputs/utxo_public.star) runs all five named tests for plain and explicit ABI yields, persistent storage across three yields, a nested yield in the second constructor, and constructor call chaining.
[`utxo_impl_abi.star`](../../starstream-to-wasm/tests/inputs/utxo_impl_abi.star) checks that a valid implementation exports one UTXO method.
[`utxo_impl_abi_err.star`](../../starstream-to-wasm/tests/inputs/utxo_impl_abi_err.star) compares all four ordered diagnostics, including the method names, expected and actual arity, and result type mismatch.
[`integer_radix.star`](../../starstream-to-wasm/tests/inputs/integer_radix.star) compares the result `288` from mixed-base literals and typed local initializers.
Local cases also cover signed radix arithmetic, overflow in `u16` initialization and reassignment, and compile-time literal diagnostics.
[`struct_definition.star`](../../starstream-to-wasm/tests/inputs/struct_definition.star) checks the declaration's record schema, including the WIT spelling of `w_z`.
[`struct_param.star`](../../starstream-to-wasm/tests/inputs/struct_param.star) checks field reads through a record argument, a mixed-sign product, and a multiplication overflow trap.
A local record case checks named lookup with asymmetric arithmetic and a Boolean field.
[`blockheight.star`](../../starstream-to-wasm/tests/inputs/blockheight.star) selects each exported script and compares the height and the two host calls made by each entry point.
[`enum_simple.star`](../../starstream-to-wasm/tests/inputs/enum_simple.star) checks the WIT case schema, and [`enum.star`](../../starstream-to-wasm/tests/inputs/enum.star) runs both original exports and compares their variant schema.
[`let_else.star`](../../starstream-to-wasm/tests/inputs/let_else.star) runs with a present and an absent option. A local enum case also observes the selected branch and its payload.
[`match_expression.star`](../../starstream-to-wasm/tests/inputs/match_expression.star) invokes its exported case and compares nested record and variant schemas from compiled WIT.
[`option_result.star`](../../starstream-to-wasm/tests/inputs/option_result.star) runs with both incoming variants and exercises internal constructors, function calls, and matches.
[`tuple.star`](../../starstream-to-wasm/tests/inputs/tuple.star) exercises tuples returned by private calls, nested tuple patterns, and literal and wildcard patterns.
A local fixture observes both a swapped tuple return combined with a Result payload and the fallback branches.
The five effect fixtures check ordered emissions, early return, parameterized results, an unhandled effect, nested re-raise, and handler lookup from a UTXO method to its caller.
[`utxo_types.star`](../../starstream-to-wasm/tests/inputs/utxo_types.star) and [`if_abi.star`](../../starstream-to-wasm/tests/inputs/if_abi.star) check compile-time WIT signatures.
The two `if_abi.star` execution cases give the original export a caller-created UTXO with or without the requested active method and compare the resulting `i32`.
The provider files are in [`kink/support`](kink/support).
The corpus checks that KRS and Wasmtime receive the same provider source. See the [file-backed source input request](docs/kink-file-backed-source-inputs.md).
[`score.star`](../../starstream-to-wasm/tests/inputs/score.star) runs its named test, its exported script, a constructor suspension, and a finish/resume sequence. Its storage projection uses the Wasm signed bit pattern for each `u64` field.
[`multiple_functions.star`](../../starstream-to-wasm/tests/inputs/multiple_functions.star) checks compilation of private declarations with zero coordination script exports.
[`import_public_key.star`](../../starstream-to-wasm/tests/inputs/import_public_key.star) compares the imported record's compiled WIT and passes a public-key value to the original script.
[`require_hash_preimage.star`](../../starstream-to-wasm/tests/inputs/require_hash_preimage.star) links the compiled SHA example and runs all three original tests.
The comparison covers successful consumption, the mismatched preimage trap, and the suspended UTXO's storage and active method count.
[`token_mint.star`](../../starstream-to-wasm/tests/inputs/token_mint.star) checks exported mint functions and executes a mint to observe token storage.
[`token_mint_burn.star`](../../starstream-to-wasm/tests/inputs/token_mint_burn.star) compares the order of mint and burn and the emitted values.
The host mint and reload cases read the token's storage before burning it, then compare the typed burn result and emitted event.
Those cases and the cleanup check on the coordination script require an empty Wasmtime resource table, instance stack, and effect stack at the end of the call.
[`token_attach.star`](../../starstream-to-wasm/tests/inputs/token_attach.star) runs the original named test and compares both suspended outputs and the identity of the token moved between them.
Its host-input cases construct UTXOs and mint tokens before the script call, pass their handles as arguments, and check the instance and effect stacks afterward.
A local regression moves one of two independently minted tokens and verifies both final holders.
[`examples/score.star`](../../examples/score.star) compares the complete ordered storage record, continuation words, and active method hashes.
Its replay case restores each pre-call snapshot in a fresh Wasmtime store, invokes the same method, and checks the restored result, storage, events, and cleanup against the live execution.
The unsigned UTXO boundary cases compare signed storage words and unsigned arithmetic across the high bit.
They also check faults in updates and in a resumed constructor.
The flow passes each argument vector as `inputs.arguments` while reading the original source file.
Local cases observe the final loop value and shadowing, integer comparisons, addition overflow, Boolean evaluation, UTXO lifetimes, and parse rejection.

The multifile cases compare [`entry_imports_helper`](../../starstream-to-wasm/tests/multifile/entry_imports_helper/) and [`importer_relative`](../../starstream-to-wasm/tests/multifile/importer_relative/) by invoking the entry script.
They also invoke both exported scripts in [`helper_script_exported`](../../starstream-to-wasm/tests/multifile/helper_script_exported/).
[`helper_type_error`](../../starstream-to-wasm/tests/multifile/helper_type_error/) checks an unsigned-negation error in the dependency.
[`helper_codegen_error`](../../starstream-to-wasm/tests/multifile/helper_codegen_error/) checks the dependency's Wasm parameter-limit error after typechecking succeeds.
[`cross_file_argument_label`](../../starstream-to-wasm/tests/multifile/cross_file_argument_label/) checks that the primary argument error belongs to the caller and that the secondary label points to the dependency's `bool` parameter.
[`cross_contract`](../../starstream-to-wasm/tests/multifile/cross_contract/) checks the entry script's scalar result, the anonymous test's completion, and resolution of the separately compiled dependency.
[`public_utxo`](../../starstream-to-wasm/tests/multifile/public_utxo/) checks a chained call to a public method on an imported UTXO, the constructor's saved yield index, and the event emitted by the named test.
Local cases check emission order, WIT names, and event retention across traps in argument evaluation and constructors.
A local dependency script with exactly 16 scalar parameters checks the supported Wasm ABI boundary.
The pinned KINK version binds helper grammar text through `variables` and forwards the original helper file to the native adapter as typed bytes.
A Rust corpus test checks that the grammar text matches the file byte for byte and that the configured path resolves to that file relative to the importer.

Parameterized `i64` cases compare checked subtraction and negation at the signed limits, quotient and remainder across operand signs, and a zero-divisor trap in a discarded expression.

## Run the corpus

From this directory, configure the local k-rust checkout at the commit pinned in `Cargo.toml` (Python 3.11+ and Cargo).
The configure script builds the portable KINK-enabled CLI and writes a local Cargo patch so the KRS collector and the definition use the same facade crate.
The hash-preimage cases read the same `sha256lib.wasm` artifact used by the upstream Wasm snapshot suite.

```sh
K_RUST=../../../k-rust
./configure "$K_RUST"
KRS="$K_RUST/target/debug/krs"

cargo build --locked --manifest-path ../../Cargo.toml -p sha256lib --target wasm32-unknown-unknown --release
cargo test --locked --test corpus
cargo build --locked --features native-oracle --bin starstream-native-oracle --target-dir target
"$KRS" kink check --corpus kink
"$KRS" kink compare --corpus kink --locked --output text
"$KRS" kink coverage --corpus kink --locked --output text
"$KRS" kink query --corpus kink --lock kink/kink.lock --locked
"$KRS" kink run --corpus kink --full --locked --output verdicts
```

Use `krs kink compare --corpus kink --locked --output json` to inspect per-case verdicts and the first difference for each mismatching projection.
Use `krs kink coverage --corpus kink --tier 1 --output text` to check rule, guard, and syntax witnesses during development.
`krs kink coverage --corpus kink` also runs automatic condition flips and refreshes the coverage lock.
The pinned KRS compiler emits a signature-check warning for the `STRING.token2string` hook used by named test selection, event name conversion, and radix literal decoding.

From the repository root, run the upstream suites covered by the assertion map with these commands.

```sh
cargo test --locked -p starstream-to-wasm --test overflow --test let_patterns --test return_paths --test multifile
cargo test --locked -p starstream-runtime --test score --test token_attach --test token_mint_burn
```

To trace a single execution and inspect its saved continuation, run:

```sh
"$KRS" run --package starstream-krs --definition main --trace kink/cases/resume-once.star
```

## Extend the specification and corpus

1. Edit the grammar and rewrite rules in [src/lib.rs](src/lib.rs). Add a source program under [kink/cases](kink/cases) or a parse negative under [kink/invalid](kink/invalid). The file globs in [FLOW.toml](kink/FLOW.toml) pick them up. For an upstream fixture, list its repository-relative path in the flow.
2. Add the program to a claim in [PATTERNS.toml](kink/PATTERNS.toml). For example, `resume-once.star` must reach a configuration holding a live UTXO with only `return;` left in its constructor.
3. Add a plausible rule edit under [kink/mutations](kink/mutations). Use the emitted rule label and K text from [definition.k](kink/definition.k). Each mutation states the misunderstanding it represents and the verdict the corpus must produce.
4. Run the checks above without `--locked`. Inspect open coverage obligations, refuted claims, and surviving mutations. Keep the regenerated `kink/definition.k` and [kink.lock](kink/kink.lock) with the change.
5. Use `--locked` to check the recorded verdicts. To rerun the mutations from scratch, give `kink run` an empty `--cache` directory. The pinned KINK version's mutation `--verify` mode leaves projection verdicts undecided.

KINK coverage counts obligations of this definition at the selected depth.
The pattern queries check the semantic results of individual source programs, and the mutation run records which programs distinguish each edited rule.
The [event condition-flip report](docs/kink-event-flips-open-application.md) describes concrete mutant executions that stop at an application with no matching equation.
The [Boolean guard report](docs/kink-condition-flips-boolean-guards.md) records a front-end refusal when a Boolean parameter also serves as a guard.
