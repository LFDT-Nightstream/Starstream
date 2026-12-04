# Original Wasm snapshot selectors

The baseline selectors `starstream-to-wasm/snapshots::inputs` and `starstream-to-wasm/snapshots::multifile` each compare an aggregate text snapshot for every fixture. Below, the denominators count original fixture directories or source files. The embedded tests have their own selector denominator. The native baseline preserves the complete output the original selectors assert. [Native wrapper](../../../starstream-to-wasm/tests/snapshots.rs) · [Fixture census](native-test-census.toml) · [KINK migration and evidence](kink-upstream-migration.toml)

| Original assertion | Fixtures | Independent comparison and disposition |
| --- | ---: | --- |
| Single-file parser AST | 40 | Normalized source ASTs agree in all 40. The 35 fixtures with selected callable or ABI declarations agree on starts and identifier ranges. At `583a8b25`, all 40 sources agree on selected expression atoms and qualified identifier ranges. The three token sources also agree on 11 atom ranges in ten callback bodies. Five native path envelopes include a trailing newline. Other compound envelopes remain open. [Declaration locations](../syntax/kink/wasm-upstream/locations/README.md) · [Completion-target atom locations](../syntax/kink/wasm-upstream/expression-locations/completion-target/README.md) · [Qualified paths](../syntax/kink/wasm-upstream/expression-locations/qualified/README.md) · [Token callback locations](../syntax/kink/wasm-upstream/expression-locations/token-bodies/README.md) |
| Single-file formatter reproduces the input bytes | 40 | Verified by the native wrapper. Formatting is outside the semantics slice because layout and comment placement are formatter behavior. |
| Single-file inference trace and typed AST | 38 | Checked declarations, signatures, and complete normalized bodies agree for all 38 original sources. The projection retains typed operands, variant bindings, effect handlers, resource members, resolved imports, and the checked raise after the early return. The inference trace records the pinned compiler's algorithm. [Checked source facts](../typecheck/kink/upstream/checked-facts/wasm-inputs/README.md) · [Whole source bodies](../typecheck/kink/upstream/checked-facts/wasm-complete-source-bodies/README.md) · [Event facts](../typecheck/kink/upstream/checked-events/wasm-inputs/README.md) |
| Single-file type errors | 2 | The two originals agree on ordered error codes and semantic source labels. The unbound name comparison identifies the exact primary range. The ABI comparison checks all four primary ranges and the arity error's related declaration range and expected and actual counts. Exact rendered text is archived. [Unbound name label](../typecheck/kink/source-origins/source-comparison/README.md) · [ABI conformance labels](../typecheck/kink/source-origins/abi-conformance/README.md) |
| Single-file Core WebAssembly, expanded `component-type`, and component WIT | 38 | Native artifact snapshots preserve these results. The typed emitter agrees on three calls to original `add.star`, the two original conditional fixtures, and `integer_radix.star` across both execution paths. The projections compare scalar results, overflow traps, and Unit completion. Direct emitter patterns check the new locals' slot indices and carriers. General Core artifact structure and component and WIT comparisons for the rewrite remain open. [Addition](../emit-wasm/kink/typed-core/FLOW.toml) · [Conditionals](../emit-wasm/kink/typed-conditionals/FLOW.toml) · [Locals](../emit-wasm/kink/typed-locals/FLOW.toml) |
| Multifile source graph and presence of a contract entry | 8 | The normalized graphs agree on paths, dependency edges, topological order, and entries. The import sidecar also compares source declaration ordinals, quoted path byte ranges, and resolved targets, including each provider's empty edge list. The native snapshot preserves its raw numeric module IDs. [Import origin evidence](../syntax/kink/wasm-workspace-upstream/import-origins/README.md) |
| Multifile checking | 8 | Six accepted workspaces agree on checked declarations, signatures, and complete normalized bodies for 14 named routines and two embedded tests across 12 source modules. The body comparison preserves resolved callee and resource identities. Two rejected workspaces agree on ordered owning modules and diagnostic families. The unsigned-negation primary range and the cross-file argument's primary and related ranges agree. [Four source ASTs](../syntax/kink/wasm-workspace-upstream/ast/README.md) · [Checked bodies](../typecheck/kink/upstream/checked-facts/wasm-workspaces/README.md) · [Diagnostic labels](../typecheck/kink/source-origins/source-comparison/README.md) |
| Multifile component WIT and helper codegen refusal | 6 workspaces | The complete freestanding coordinator export sets agree on all six component entries across five workspaces, including both entries of `cross_contract`. All seven exports agree on their scalar signatures. Both peers identify the original flat-parameter refusal with the primary label at bytes `[37, 41)` in `helpers/wide.star`. The public UTXO's checked event import agrees with the decoded component name and signature. Physical WIT comparisons remain parked. [Selected coordinator exports](../interpret/kink/graph/exports/component-interface/README.md) · [Script ABI budget](../emit-wasm/kink/script-abi/README.md) · [Public UTXO event interface](../typed-ast/kink/event-interface/multifile-public-utxo/README.md) |
| Embedded guest outcomes | 20 tests | All 20 have an independent comparison for their named observations. All 18 returning tests have saved logical UTXO output-context agreement. The completion-target batch adds eight comparisons covering six empty lists and three live outputs across two tests. [Selected embedded output contexts](../interpret/kink/graph/exports/embedded-output-context-completion-target/README.md) |

Across all 40 original single-file fixtures, the written type comparison agrees on 135 identifier ranges with their written owners, plus three tuple ranges.
Seven fixtures have no written identifiers in this projection.
The native result tuple in `tuple.star` includes one trailing space and has a separate report-only comparison. [Written type annotation ranges](../syntax/kink/wasm-upstream/type-annotation-origins/README.md)

All 40 single-file AST peers also agree on constructor identifiers written in patterns.
Three fixtures contain 11 constructor paths and 22 identifier ranges with their callable owners and source order.
The other 37 are absence controls. [Pattern constructor comparison](../syntax/kink/wasm-upstream/pattern-constructor-origins/completion-target.toml)

The aggregate and resource identifier comparison covers the same 40 sources, including sources that the checker rejects.
The 22 positive fixtures contain 29 declaration identifiers, 11 variant identifiers and 19 field identifiers.
Both parsers agree on spelling, byte range, order and ownership, as well as absence in the remaining 18 fixtures. [Aggregate and resource comparison](../syntax/kink/wasm-upstream/named-declaration-origins/completion-target.toml)

The frozen raw AST snapshots contain 149 block spans and 133 statement spans across the 40 inputs.
Of those spans, 129 block spans and all 133 statement spans include padding.
Five locked peers agree on the 20 raw spans that end adjacent to their delimiter and on one empty control.
They preserve each routine identifier, block role, and ordinal for 19 match arms ending before a comma and one binding fallback ending before a semicolon. [Block range comparison](../syntax/kink/wasm-upstream/block-origins/completion-target.toml)
The existing brace-core comparison matches all 37 explicit brace wrappers it exposes.
Exact padded endpoints and fused declaration or statement envelopes require the scanner layout observation. [Scanner layout occurrences](krs-typed-source-origins.md#scanner-layout-occurrences)

The eight original workspaces are first compared at the source loader and then at the checked graph.
The checked comparison accepts `helper_codegen_error` before the ABI check attributes its refusal to `wide`.
The typechecking and ABI comparisons both verify their primary helper label against the pinned native implementation. [Workspace graphs](../syntax/kink/wasm-workspace-upstream/direct/README.md) · [Checked workspaces](../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/workspaces/README.md) · [Source range evidence](krs-typed-source-origins.md)
The multifile wrapper snapshots workspace loading, type or code generation errors when present, and component WIT for successful entries.
The checked-body peers extend that fixture cohort at the typed graph boundary. [Native workspace wrapper](../../../starstream-to-wasm/tests/snapshots.rs) · [Checked-body peers](../typecheck/kink/upstream/checked-facts/wasm-workspaces/README.md)
Both original wrapper selectors passed against the frozen native snapshot files with `INSTA_UPDATE=no`.
The aggregate parity gate tracks release proof receipts under their own selectors. [Native release assertion audit](proof-assertion-audit.md)

### Multifile wrapper scope

The strict gate checks independent evidence for all eight workspace graphs and import origins, six accepted check results and complete bodies, both type refusals with source labels, and the helper ABI refusal.
For each of the six components it checks logical exports, imports and interface applicability, including resource adapter signatures.
The two embedded guests must agree on completion, ordered events, and UTXO outputs.
The frozen native wrapper covers Rust graph debug rendering and numeric module IDs, rendered diagnostic text, and serialized component WIT.
Those representations are native-only for this selector while emission is parked.

The unsigned-negation label comparison uses byte range `[28, 29)` in `helpers/negate.star`, the same source and label as the original helper-error test.
The graph, diagnostics and label comparisons retain their recorded revisions.
The multifile fixture tree `0e10dcf190817402b2bed0f121ae4e7d89ad8d51` and snapshot tree `512d1b81afce70cf801afd5883d5509a7abc5705` are identical at `87d5d7ad9a1d` and `583a8b2511f3`.
The latter revision's native wrapper passed with snapshot updates disabled. [Label comparison](../typecheck/kink/source-origins/source-comparison/README.md) · [Frozen native wrapper receipt](native-baseline.toml) · [Scope verifier](../upstream-artifact-presence.ts)

### Component interface receipts

At the completion target, both sides agree on the complete test export labels and arities for all six successful component entries.
The two original exported tests have zero parameters and results, and four entries have empty test sets.
This observes each entry's test membership, while the guest comparisons observe execution. [Workspace test export comparison](../interpret/kink/graph/exports/embedded-test-completion-target/README.md)
All 38 accepted original single-file components also agree on the complete set of embedded test exports.
Ten expose 18 test labels with zero parameters and results per test. The other 28 have empty test export sets. [Single-file test export comparison](../interpret/kink/graph/exports/embedded-test-single-file-completion-target/README.md)
The original `public_utxo` component agrees with the checked graph on the public method set and explicit signatures.
Wasmtime verifies that each method borrows the nominal resource from its own interface and that the import and export have distinct resource identities. [Resource method comparison](../typed-ast/kink/resource-interface/multifile-public-utxo/README.md)
At the completion target, both sides also agree that `new()` has no explicit arguments, returns the nominal Counter, and the source declares no storage fields.
The native observer records the generated context, continuation fields and upcast adapter separately. [Constructor and declared storage](../typed-ast/kink/resource-interface/multifile-public-utxo-completion-target/README.md)
The original `cross_contract` coordinator import resolves to `other.star::helper` with no parameters and one i64 result, and the selected provider has no such import.
The native observer verifies the external ID against the compiled provider component. [Coordination import](../interpret/kink/graph/cross-contract/component-import/README.md)
The six full-workspace components agree on the complete event and coordinator import sets and their scalar signatures.
Each family appears once and has five exact empty controls.
The native comparison loads the whole workspace so the selected cross-contract consumer retains its linked coordinator import. [Workspace import comparison](../typed-ast/kink/component-imports/original-multifile-completion-target/README.md)
All six components agree on local resource and named aggregate membership.
`public_utxo` alone imports and exports the declared Counter resource.
Every selected component has empty named record and variant import and publication sets.
Generated storage and builtin aliases retain their own native observations. [Workspace resource comparison](../typed-ast/kink/resource-interface/original-multifile-completion-target/README.md)
The six emitted entries from five original workspaces also agree on empty explicit host imports, dynamic UTXO imports, effect imports, and effect-handler exports.
Three original workspaces are refused before component emission and have separate diagnostic observations. [Workspace host and effect ABI comparison](../typed-ast/kink/abi-interface/original-multifile-membership-completion-target/README.md)
The six emitted workspace entries agree on standard interface conformance and checked import applicability.
All six import the builtin interface, and only the selected `public_utxo` entry imports UTXO context for its linked Counter declaration. [Workspace standard interfaces](../typed-ast/kink/host-interface/original-standard-workspaces-completion-target/README.md)
All six workspace entries agree on resource adapter applicability.
Counter is the only published resource and contributes three logical storage and upcast signatures.
The contract peer checks the typed signatures and ownership, and the checked graph peer checks resource membership. [Workspace resource adapters](../typed-ast/kink/resource-interface/original-adapter-workspaces-completion-target/README.md)

At the completion target, 11 original single-file components agree on all 12 named event imports, including their ABI-qualified names and ordered parameter labels and scalar types.
The complete membership comparison also confirms 27 empty event import sets, including the original effect-only component. [Single-file event import comparison](../typed-ast/kink/event-interface/original-inputs-completion-target/README.md) · [Full event membership](../typed-ast/kink/event-interface/original-inputs-membership-completion-target/README.md)
All 38 accepted original single-file components agree on their dynamic UTXO and effect import sets.
Eleven components expose ten dynamic methods and six effects, and 27 have neither interface.
The native peer checks the builtin UTXO alias and each borrowed receiver. Nominal source ABI ownership is a checked-artifact observation.
The strict audit checks each saved peer against its original snapshot source path.
For the hash-preimage symlink, both observers also verify the pinned digest of the linked Wasm fixture. [Dynamic UTXO and effect imports](../typed-ast/kink/abi-interface/original-inputs-completion-target/README.md)

All 30 original single-file components with scalar-only coordinator signatures agree on their complete logical freestanding export sets at the completion target.
Seventeen have 19 exports with matching names, ordered parameter labels and types, and results.
Thirteen have no freestanding exports.
The other eight original components agree on the ten structured or resource signatures, including borrow and own carriers and nominal resource identity.
Record parameters compare structurally, and imported WIT alias provenance has separate checked evidence.
Together the two cohorts cover logical freestanding exports in all 38 accepted single-file snapshots. [Scalar exports](../typed-ast/kink/component-exports/original-single-file/README.md) · [Structured exports](../typed-ast/kink/component-exports/original-structured-completion-target/README.md)

All 38 accepted single-file originals agree on the named record and variant declarations published in the component world.
Six components expose four records and five variants, and 32 expose neither.
The paired observations retain checked labels separately from their WIT shape.
For example, `Message::Point` has checked labels `x` and `y` and a published two-position tuple payload. [Named aggregate comparison](../typed-ast/kink/component-exports/original-named-types-completion-target/README.md)

The same 38 components agree on explicit host imports.
The two positive observations are Cardano's `block-height() -> i64` and the ledger-owned `public-key` record with its `dummy: u64` field.
The other 36 agree on an empty import set, including the linked SHA-256 library fixture. [Explicit host import comparison](../typed-ast/kink/host-interface/original-inputs-completion-target/README.md)
All 38 single-file components also agree on builtin and UTXO-context conformance and checked applicability.
Every component imports builtin, and 12 import UTXO context.
The conformance peer compares the independently decoded native component against the pinned WIT contract. The applicability peer reads the selected checked graph. [Single-file standard interfaces](../typed-ast/kink/host-interface/original-standard-inputs-completion-target/README.md)
All 38 single-file entries agree on resource adapter applicability, including 24 empty sets.
The 15 published resources contribute 45 logical storage and upcast signatures.
All selected self interfaces omit downcast in the pinned fixtures.
Both scopes preserve storage byte encoding and generated adapter bodies as physical emission observations. [Single-file resource adapters](../typed-ast/kink/resource-interface/original-adapter-inputs-completion-target/README.md)

All 38 accepted components agree on the set of exported effect handlers and their logical signatures.
Five components expose six members, and 33 have none.
The native observer verifies each interface owner, the leading frame argument and the status carrier.
The checked observer verifies that repeated clauses export a single member, including both clauses for `effects/hello` in the recursion fixture. [Effect handler export comparison](../typed-ast/kink/abi-interface/original-handler-exports-completion-target/README.md)

The three original token files agree on their declared storage types and indexed flags and their nominal callback signatures at the completion target.
The native observer verifies callback ownership using both component resource interfaces and records the physical carriers separately. [Token interfaces](../typed-ast/kink/resource-interface/original-tokens-completion-target/README.md)

The twelve original single-file components with local UTXO exports agree on all eleven constructors, eleven methods and their explicit logical signatures.
The comparison includes the original empty component, checks nominal ownership in Wasmtime and records transport and ABI import membership as separate observations. [Original local UTXO interfaces](../typed-ast/kink/resource-interface/original-utxos-completion-target/README.md)
All 38 accepted single-file components agree on complete local resource membership.
Fourteen have 15 resources across 12 UTXO and three token entries.
The native observer resolves each world alias to its declared self import and verifies the distinct local export identity. [Local resource membership](../typed-ast/kink/resource-interface/original-local-membership-completion-target/README.md)
All 12 original local UTXO exports agree on declared storage field publication.
Four components contain six declared fields, and eight have no declared fields.
The comparison preserves source field order and signedness and checks the corresponding names and scalar carriers in the decoded component. [Declared UTXO storage](../typed-ast/kink/resource-interface/original-utxo-storage-publication-completion-target/README.md)
The matched concrete UTXO import comparison agrees on eleven constructors, two explicit public methods and seven ABI methods exposed across every syntactic yield.
The declaration-only case has empty concrete members, and Counter's exported `extra` is absent from its imports. [Matched concrete imports](../typed-ast/kink/resource-interface/original-utxo-imports-completion-target/README.md)

The compound-location peers compare all 118 measured equal original ranges, including the chained call receiver and binaries whose right operand ends with an integer literal.
The raw inventory retains 38 trailing-padding differences. [Compound source locations](../syntax/kink/wasm-upstream/expression-locations/compound/README.md) · [Additional binary and chained ranges](../syntax/kink/wasm-upstream/expression-locations/compound/equivalent/README.md) · [Integer right-edge ranges](../syntax/kink/wasm-upstream/expression-locations/compound/literal-right-edge/README.md)
Typed source children expose the exact unpadded ranges of all 18 original method heads and ten original standalone yield expressions.
The joined locked run covers 15 comparisons, including five additional ranges on authored controls.
Two padded controls reproduce the measured one-byte difference at the scanner-layout boundary. [Method and yield source locations](../syntax/kink/wasm-upstream/expression-locations/compound/method-yield-core/README.md)
The direct field comparison agrees on the spellings and ranges of all 101 selected callees, member names, yield ABI names, narrowing identifiers, and `error` expressions in the original snapshots.
Twenty-two sources contain these fields, and 18 agree on empty observations. [Direct expression fields](../syntax/kink/wasm-upstream/expression-locations/direct-fields/README.md)
The bare-read comparison agrees on 43 exact wrapper ranges across 11 originals.
The qualified `Option::None` control independently confirms the native range with its LF and the shorter KRS range before comparing the identifier components.
The audit records all 44 padded bare-read wrappers alongside their already compared identifiers. [Bare-read wrapper comparison](../syntax/kink/wasm-upstream/expression-locations/read-wrappers/README.md)
The pinned snapshots contain no type warning sections.
Locked comparisons across all 40 single-file fixtures and eight workspaces agree on an empty warning list.
Both observers read the actual checker warnings on accepted and rejected inputs. [Single-file comparison](../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/README.md) · [Workspace comparison](../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/workspaces/README.md)
The `cross_contract` embedded test agrees on empty application events and UTXO outputs. The existing guest comparison also checks completion, the Unit result and the ordered calls. [Pinned test snapshot](../../../starstream-to-wasm/tests/snapshots/multifile@cross_contract.snap) · [Event and output comparison](../interpret/kink/graph/cross-contract/embedded-observations/README.md) · [Call-order evidence](../interpret/kink/graph/cross-contract/README.md)
The original token attachment test agrees on ABI ownership for all three ordered events.
The `my-token-events` interface produces `attached(U64(1))`, `detached(U64(0))` and `attached(U64(1))`. [Qualified event comparison](../interpret/kink/graph/exports/embedded-events-completion-target/README.md)

The original `error.star` and `while_simple.star` now have five locked runtime comparisons.
They exercise the checked guest and the pinned Core Wasm in Wasmtime and observe explicit traps and Unit completion. [Original runtime cases](../interpret/kink/graph/original-control-flow/README.md)

Four original resource fixtures have complete normalized checked-body comparisons for their 21 named routines and ten embedded tests in source order.
The projection preserves nominal receiver identities and uses the pinned SHA-256 library dependency for the preimage fixture. [Whole resource bodies](../typecheck/kink/upstream/checked-facts/wasm-complete-resource-bodies/README.md)
The two original tuple and match fixtures also agree on all nine routines and their 15 ordered match arms.
The comparison retains typed field paths, lexical bindings, operands, and nested variant tags. [Whole pattern bodies](../typecheck/kink/upstream/checked-facts/wasm-complete-pattern-bodies/README.md)
The complementary 27 original inputs agree on full normalized bodies, including unit and payload constructors of Option and Result, ordered success and fallback bodies for variant let-else, and the owner and ordinal of the private UTXO member called by its constructor. [Whole source bodies](../typecheck/kink/upstream/checked-facts/wasm-complete-source-bodies/README.md)
All five original effect fixtures agree on complete normalized bodies for six named routines, six embedded tests, and seven handler clauses.
The typed peers retain the unreachable `raise Hello();` after `return;` in `effect_early_return.star`.
Native execution and the KRS guest complete with no application events for that embedded test. [Whole effect bodies](../typecheck/kink/upstream/checked-facts/wasm-complete-effect-bodies/README.md)

The progress report groups stage-specific evidence by the corresponding native observation and exposes the original fixture denominator for each group.
A scoped agreement can cover part of an observation, such as one logical import in a component interface.
The two Rust wrapper selectors stay open until their applicable observations have independent evidence or an audited disposition. [Progress report](progress.html)
