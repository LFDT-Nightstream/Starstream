# Starstream KRS semantics

The [package and KINK progress report](docs/progress.html) shows current work assignments, which artifact each downstream task depends on, parked packages, and saved verdicts down to individual cases.
Packages sharing an assignment appear in the same lane count. The separate live-run count shows tracked KINK processes at report generation time.
Run `bun progress.ts` to refresh the report and the [architecture's manifest index](docs/architecture.html#test-flow-index) from the roadmap, [`docs/progress.toml`](docs/progress.toml), and KINK corpora.
To record a new KINK run on that page, use `KRS="$KRS" bun progress.ts run typecheck typecheck/diagnostics-kink/parity compare --locked`.

The [package dependency map](docs/architecture.html#package-order) shows the native and KRS transaction paths, the artifacts they pass, and the order for verifying their handoffs.
The architecture page shows what runs today, which pieces are composed outside the KRS rules, and which boundaries remain open. [Current architecture](docs/architecture.html#review) · [Rules and adapters](docs/architecture.html#adapter-boundary) · [Transaction composition](docs/architecture.html#composition) · [Traces and refinement](docs/architecture.html#traces) · [Editor tooling](docs/architecture.html#editor-tooling)

The [Starstream integration machine](integration/src/lib.rs) embeds the interpreter’s guest state and drives execution cases.
Its shared [evaluator](interpret/src/runtime.rs) runs scripts, helper functions, and UTXO methods with the same instructions and call frames.
The [UTXO rules](interpret/src/runtime/utxo.rs) define instance storage and suspended activations.
The [fixture driver](integration/src/testing/driver.rs) resolves test handles, saves snapshots, and records ordered observations.

## Artifact pipeline

For the scalar and unit-returning subset, each stage can be run separately from this directory.

```sh
export KRS
bun syntax/run.ts ../../starstream-to-wasm/tests/inputs/add.star |
  bun typecheck/run.ts --ast |
  bun interpret/run.ts '[{"CallScript":{"name":"add","arguments":[7,5]}}]'
```

| Stage | Artifact or observation | Corpus |
| --- | --- | --- |
| `syntax/` | Source AST | [Parser comparison](syntax/kink/FLOW.toml) |
| `typecheck/` | Shared `TypedProgram` terms defined in `typed-ast/` | [Typed artifact comparison](typecheck/kink/FLOW.toml) and [acceptance comparison](typecheck/acceptance-kink/FLOW.toml) |
| `interpret/` | Results, traps, and ordered observations from checked artifacts | [Program comparison](interpret/kink/FLOW.toml) and [module graph comparison](interpret/kink/graph/FLOW.toml) |

The interpreter corpus regenerates its input artifacts from the same source fixtures through the first two stages.
The checked artifact comparison and interpreter comparison are separate from the root integration corpus.

### What the corpus verifies

The [independent diagnostic comparison](typecheck/diagnostics-kink/parity/FLOW.toml) starts from Starstream source and runs the standalone KRS parser and checker.
The [checked source execution flow](interpret/kink/source-execution/FLOW.toml) also passes the checker output to the interpreter.
The [transaction handoff](integration/kink/handoffs/FLOW.toml) elaborates a source graph before invoking the interpreter and ledger client.

The [legacy integration corpus](integration/kink/FLOW.toml) can elaborate source directly to an execution image or load an image from a fixture.
Its [acceptance flow](typecheck/acceptance-kink/FLOW.toml) also uses the older source elaborator.
These flows preserve compatibility and runtime evidence while their cases move to the standalone pipeline.
The [effects corpus](interpret/kink/effects/README.md) runs embedded test declarations directly from a checked module graph.
The [host corpus](interpret/kink/host/FLOW.toml) uses hand-authored typed programs to exercise request/reply behavior in isolation.
The [diagnostic snapshot corpus](typecheck/diagnostics-kink/FLOW.toml) records native messages and source locations.
Full parity requires the original source and the owning KRS stages wherever the assertion depends on those stages.

```sh
KRS="$KRS" bun interpret/kink/generate.ts
"$KRS" kink compare --corpus interpret/kink --locked --output text
"$KRS" kink query --corpus interpret/kink --locked
```

`typecheck/` owns scalar source planning, type constraints, and construction of the shared typed AST.
`interpret/` owns typed-input execution, guest state, and lowering to its internal instruction representation.
The root integration definition combines those guest rules with fixture actions for resource lifecycle and native comparisons.
The standalone interpreter takes invocations, while its KINK comparison uses the root adapter to carry source bytes alongside the generated typed input.
The standalone checker emits typed ABI declarations and UTXOs for the slice with `i64` storage, linear constructors, bare and ABI-qualified yields, and scalar or unit methods.
The typed interpreter lowers those terms to guest instructions and assigns continuation numbers.
Resource KINK cases feed the generated typed input to the integration wrapper, which uses the same guest rules and adds fixture actions and native source transport.
The existing direct source-to-image adapter still handles the wider historical corpus during migration.
The graph checker now preserves module identities, dependency-only imports, and selected contract entries in `TypedModuleGraph`.
The interpreter accepts the graph directly and selects a declared entry.
It exposes scripts from the selected module and its reachable helper modules. Scalar calls within that component use resolved declaration identities.
The [module graph execution flow](interpret/kink/graph/FLOW.toml) compares the generated graph’s execution with the native compiler’s multi-file path.
The [KINK implementation fixture input request](docs/kink-implementation-fixture-inputs.md) describes how to pair the native source bundle with a checked artifact without adding it to the checker or interpreter’s inputs.
Use `bun typecheck/run.ts --entry <entry.star>` for the source-to-graph entry point or `bun typecheck/run.ts --graph` for the serialized source graph.
Use `bun syntax/module-graph.ts --workspace <directory>` to produce a source graph with every declared contract entry before checking that graph.
Pipe the result to `bun interpret/run.ts --entry <module-id> '<actions-json>'`.
The entry argument is optional for a graph with one declared entry.

The interpreter’s [host rules](interpret/src/host.rs) publish a WIT function identity, evaluated arguments, the expected result type, and a request ID.
The continuation stays with the guest while it waits.
The standalone interpreter accepts scripted `HOST_REPLIES`.
The [host KINK cases](interpret/kink/host/FLOW.toml) exercise pause, resume, and an invalid reply against a hand-authored typed artifact.
The source checker resolves WIT imports against the supplied `WIT_BINDINGS` catalog and sends direct scalar runtime calls through the request/reply interface.
Pass a catalog with `bun typecheck/run.ts --wit <catalog.json> <source.star>`.
The [Cardano binding catalog](../cardano-ledger-krs/starstream-wit-bindings.json) lives beside the Starstream language workspace.
Each embedding supplies its own catalog and host replies.
The handoff includes an aliased import, a discarded host result, and a returned host result.
The current Cardano comparisons use the same inputs in the typed KRS guest and the pinned native component. They compare ordered host calls, script results and rejection. [Cardano interpreter cases](../cardano-ledger-krs/kink/interpreter/FLOW.toml) · [Host rejection](../cardano-ledger-krs/kink/host-rejection/FLOW.toml)
Broader WIT signatures and guest re-entry through a host call remain open.
The ledger client owns input reference lookup and transaction construction.
The ledger server owns submission and persistent state.
See the [client boundary](docs/architecture.html#transaction-mode).

## Syntax corpus

The [syntax package](syntax/) owns the source grammar.
The execution definition imports its `ast` facet.
The standalone `parse` facet exposes the AST as an end cell and has a [KINK flow](syntax/kink/FLOW.toml) for comparing AST shape and parser rejection with the native compiler.

After configuring KRS and building the native oracle as described below, run:

```sh
"$KRS" kink compare --corpus syntax/kink --locked --output text
"$KRS" cases --package starstream-syntax --definition parse syntax/kink/cases/*.toml
```

## Source-to-image acceptance during migration

The `starstream-krs:check` facet elaborates source or a serialized source AST using the same rules as `main`.
Its [KINK flow](typecheck/acceptance-kink/FLOW.toml) compares acceptance and rejection with native type checking before Wasm lowering.
Its successful result is still the execution image.

```sh
"$KRS" kink compare --corpus typecheck/acceptance-kink --locked --output text
KRS="$KRS" bun typecheck/test-handoff.ts
```

## Typed artifact

The [typed AST package](typed-ast/) owns the shared typed vocabulary.
`starstream-typecheck:main` takes a parsed AST, solves types, and produces a `TypedProgram` for the scalar and UTXO slices.
The artifact includes parameter and local slots, inferred widths, mutable bindings, assignments, expression statements, and scalar and unit return paths.
The [typed artifact comparison](typecheck/kink/FLOW.toml) projects those fields, UTXO members, storage, and ABI names from the native typed AST.
The checker reports forms outside the current artifact vocabulary as unsupported.
`starstream-interpret:run` consumes the artifact directly.
The scalar Wasm backend consumes the same artifact and accepts the checked module graph for a selected contract.

```sh
"$KRS" kink compare --corpus typecheck/kink --locked --output text
"$KRS" kink query --corpus typecheck/kink --locked
KRS="$KRS" bun typecheck/test-handoff.ts
```

## Wasm output

The emitter rewrite targets shared module and instruction terms from [Wasm KRS](../wasm-krs/README.md).
The first milestone lowers a selected checked scalar export and compares its invocation with native compilation. [Rewrite status and boundaries](docs/architecture.html#wasm-mode)

### Earlier scalar prototype

The [Wasm package](emit-wasm/) consumes a shared checked program or a selected contract from a `TypedModuleGraph` and emits core WebAssembly text and a WIT world.
The Bun entry point uses `wasm-tools` to package and validate the component.
The scalar backend lowers branches directly to structured Wasm and supports checked and wrapping arithmetic at all eight integer widths.
The scalar control corpus compares short-circuit expressions and loop scope across emitted Wasm, the KRS interpreter and the native compiler. [Control flow cases](emit-wasm/kink/scalar-control/README.md)
The checked-graph corpus compares named calls to embedded helper scripts, direct exports from helper modules, and importer-relative dependencies. [Checked-graph flow](emit-wasm/kink/graph/README.md)
Resource ABI, imports between independently emitted contracts, and effects remain open in the Wasm backend.

```sh
KRS="$KRS" bun emit-wasm/build.ts ../../starstream-to-wasm/tests/inputs/add.star -o /tmp/add.wasm
wasmtime run --invoke 'add(-8, 13)' /tmp/add.wasm
bun install --frozen-lockfile
KRS="$KRS" bun emit-wasm/kink/compare-execution.ts
```

The prototype comparison reuses calls from existing KINK cases and their locked interpreter expectations. Its saved evidence has 223 native agreements and one separately reported unreachable-tail defect witness.
It runs the emitted components with Wasmtime and compares the results and traps to the native compiler and runtime. [KINK component observer request](docs/kink-component-execution-observer.md)
Run it after building the native oracle. The Bun script reads KINK’s TOML with BigInt support to preserve full-width integer arguments on both execution paths.

## Upstream test migration

The [architecture handoff cases](integration/kink/handoffs/README.md) use committed source inputs and provisional native oracles to review static, guest, ledger, and interleaving interfaces before package fan-out.

The [native test census](docs/native-test-census.toml) is the baseline for the [KINK migration map](docs/kink-upstream-migration.toml).
The map records applicable upstream selectors, their KINK observations, and pending projections independently of pass status.
The [upstream syntax corpus](syntax/kink/upstream/FLOW.toml) includes parser acceptance cases, negative parser cases, and native parser snapshots.
The [Bun importer](syntax/kink/upstream/generate-snapshots.ts) extracts source from upstream snapshots and places fragment tests inside a script so they can use the whole-file parser.
The [upstream module-loader corpus](syntax/kink/module-graph-upstream/FLOW.toml) pins canonical imports, graph membership, contract entries, reachability, and resolution errors prior to typechecking.
The [Tree-sitter sources](syntax/kink/tree-sitter-upstream/FLOW.toml) also exercise parser acceptance and rejection. The original concrete syntax trees remain linked from the migration map.
The [upstream typecheck corpus](typecheck/kink/upstream/FLOW.toml) independently compares acceptance.
The [native typechecker snapshot corpus](typecheck/kink/upstream/native-snapshots/FLOW.toml) keeps the expected single-file inference reports, diagnostics, and warnings in Git.
The [Bun importer](typecheck/kink/upstream/generate-snapshots.ts) regenerates those fixtures from the pinned upstream snapshots.
KINK's `.kink-flow/` directories hold the local run cache. Keep the corpus manifests, expected snapshots, and `kink.lock` alongside the test sources.
The [typechecking algorithm cases](typecheck/kink/algorithm-upstream/FLOW.toml) expose builtin package resolution, runtime signatures, and exhaustiveness through source-level witnesses.
The [upstream workspace diagnostics corpus](typecheck/diagnostics-kink/upstream/FLOW.toml) preserves the native module-graph test workspaces. Its native observer stops after typechecking and records acceptance or the emitted diagnostics.
The [upstream Wasm corpus](emit-wasm/kink/upstream/FLOW.toml) pins component WIT, core Wasm, expanded component metadata, and the codegen rejection from the native snapshots.
The Wasm harness's [parser corpus](syntax/kink/wasm-upstream/FLOW.toml) pins the whole-program AST. Its [typechecker corpus](typecheck/diagnostics-kink/wasm-upstream/FLOW.toml) pins typed ASTs, inference traces, and type diagnostics.
The [workspace graph corpus](syntax/kink/wasm-workspace-upstream/FLOW.toml) compares the recorded module count, topological order, contract entries, and import edges with their source spans.
The [embedded test corpus](interpret/kink/upstream/FLOW.toml) pins ordered events, UTXO outputs, and runtime failures from the native snapshots. The migration map links these expectations to the corresponding source and test entry.
The two aggregate native wrapper selectors have an assertion-by-assertion review of checked, open, and parked evidence. [Wasm snapshot assertion audit](docs/wasm-snapshot-assertion-audit.md)
The hash-preimage cases take the prebuilt `target/wasm32-unknown-unknown/release/sha256lib.wasm` from the repository, with an optional `STARSTREAM_UPSTREAM_SHA256LIB` override. The native observer reports `could-not-apply` if the library is unavailable.
The [native interpreter unit cases](interpret/kink/native-interpreter/FLOW.toml) encode the original typed arithmetic and local-assignment assertions as interpreter inputs.
The [native host and proof corpus](interpret/kink/native-upstream/FLOW.toml) preserves upstream assertions by invoking individual Rust harness selectors through a KINK snapshot projection.
Each case resolves its inputs inside the original Rust test, including trace mutations, typed argument matrices, and nested workspace fixtures.
This projection observes the native assertion verdict. Direct comparisons with KRS host state and interleaved traces still need semantic observers.

The native harness projection reads a JSON manifest named by `STARSTREAM_NATIVE_TEST_BINARIES`.
The manifest supplies `revision` and a `binaries` map from suite IDs to entries with the compiled test binary's absolute `path`.
An entry's optional `allow_ignored` flag enables its ignored proof or Quint cases.
The observer uses supplied binaries from the pinned revision. A missing suite or an unselected test yields `could-not-apply`.
The migration map records the original snapshot and wrapper by native test selector.

## Native revisions

Each leaf names the revision its native sources come from.
A pinned leaf names its commit in its own sources, and its saved evidence stays attested at that pin.
A leaf that names [`checkout`](native-revision.ts) reads them from the working tree, so it compares KRS with the native runtime built from the same checkout.
The shared [native ledger oracle](integration/kink/handoffs/native-ledger-oracle/Cargo.toml) always builds from the checkout. Observers built from an archive build at their leaf's pin.
Pinned leaves that observe through the shared oracle take those observations at the checkout.
A behaviour change switches each leaf it affects to `checkout`. Moving a pin is a separate remeasurement.

## Original corpus migration

The [migration inventory](corpus-migration.ts) reads the exact `fbb7afd` manifest, assertions, and comparison lock from Git.
It groups cases by their primary workstream and lists every stage that needs evidence for each case.

```sh
bun corpus-migration.ts
bun corpus-migration.ts --workstream host-and-replay
bun corpus-migration.ts --json
```

Reuse the source paths in the syntax corpus.
Keep argument variants, expected observations, and dependency bindings from the original manifest for downstream flows.
Use the manifest entry numbers in the inventory to locate those bindings.
The inventory does not re-encode numeric inputs, since JavaScript numbers cannot represent every Starstream integer or resource identifier exactly.
Use lossless typed input encodings when transporting these values through Bun.
A comparison with the same case ID is a lead for auditing the migrated assertions.

## Integration corpus

The integration crate is the workspace member named `starstream-krs`.
Its `kink/` flow covers cross-stage execution and retains earlier case IDs, including IDs that contain former fixture paths.
The parser and checker own their source fixtures. The interpreter owns execution programs and authored resource images. The Wasm backend owns component shape fixtures.
The native diagnostic corpus, its input definition, its observer and inventory audit live together under `typecheck/diagnostics-kink/`.
The parser and typed-AST observers live in the KINK folders they serve. The shared oracle executable assembles those observers.
The existing locks are preserved as recorded evidence. This layout move did not refresh them.

The [KINK execution flow](integration/kink/FLOW.toml) runs the scalar arithmetic cases from Starstream source through independent KRS parsing and elaboration.
The [UTXO frontend](integration/src/source/utxo.rs) builds storage and bare-yield continuations directly from source for the source-backed resource cases. The existing counter cases also exercise the evaluator from authored images.
It covers checked and wrapping arithmetic at all eight integer widths, helper calls and caller locals, and interleaved execution, retirement, and reload of two UTXOs.
The cases compare completion and ordered observations from the same driver actions.
The [execution patterns](integration/kink/PATTERNS.toml) and [integer patterns](integration/kink/INTEGER-PATTERNS.toml) assert the expected outcomes independently of differential agreement.

From the Starstream KRS workspace, configure the local k-rust checkout at the revision pinned in Cargo.toml. Configuration requires Bun and Cargo.

```sh
K_RUST=../../../k-rust
bun configure.ts "$K_RUST"
KRS="$K_RUST/target/debug/krs"
cargo test --locked -p starstream-krs --test corpus
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
"$KRS" kink check --corpus integration/kink
"$KRS" kink compare --corpus integration/kink --locked --output text
"$KRS" kink query --corpus integration/kink --lock integration/kink/kink.lock --locked
bun parity-status.ts
```

Source-backed UTXO execution covers mutable `i64` storage, constructor arguments, bare and explicit ABI yields, and public methods with zero parameters and unit or `i64` results.
The driver compares zero-initialized fields, yield numbering across a resource’s constructors, method availability, retirement, and save/reload across stores.
This UTXO frontend currently lowers to the interpreter image. The checker resolves zero-parameter ABI method declarations and implementations and attaches their capabilities only at yields that name the ABI. The standalone artifact pipeline now models this linear resource slice. Richer ABI signatures, resource operations inside coordination scripts, and component emission remain open.

When changing execution behavior, update the corresponding source case and any authored image in the flow, assert the expected observations, and regenerate the comparison and query locks by running those commands without `--locked`.
Use `kink coverage --corpus integration/kink --tier 1` to inspect rule, guard, and syntax reachability.

Independent KRS parsing and source elaboration cover positional parameters, lexical locals, width inference, typed arithmetic, equality, discarded expressions, conditional branches, and explicit returns.
Tail-position matches cover scalar literals and unit. Bindings cover nested irrefutable tuples and scalar literal `let … else`.
KINK compares nested tuple arguments and results through the Wasm component script interface.
The source-acceptance projection checks malformed syntax and static rejection separately from execution.
The arithmetic corpus exercises all 287 mapped cases across the 70 native overflow tests.
The current cases exercise all eight native return-path assertions and all eight assertions from the four native `let` pattern tests. [Upstream assertion map](docs/upstream-assertions.toml)
The scalar-source milestone also requires correct tokenization of compact binary expressions and unary plus. [Native overflow tests](../../starstream-to-wasm/tests/overflow.rs) · [Assertion map](docs/upstream-assertions.toml) · [Numeric lexing](docs/semantics-review.md#numeric-lexing)

The [upstream assertion audit](audit-upstream-assertions.ts) checks mapped case IDs against current locked comparisons, explicit expectations, and native harness passes.
For a confirmed native failure, the same case supplies a native defect snapshot and an explicit KRS expectation for the specified behavior.

```sh
"$KRS" kink compare --corpus integration/kink --locked --output json > /tmp/starstream-compare.json
"$KRS" kink query --corpus integration/kink --lock integration/kink/kink.lock --locked --no-explain > /tmp/starstream-query.json
bun audit-upstream-assertions.ts /tmp/starstream-compare.json /tmp/starstream-query.json
```

The [parity inventory](docs/parity-inventory.toml) records canonical evidence and pending obligations. Historical cases remain available as source fixtures. [Archived verdicts](docs/legacy-execution.lock) · [Dependency roadmap](docs/semantics-roadmap.toml) · [Semantics review](docs/semantics-review.md)
The roadmap pins the current native reference and defines completion gates for each package. The parity report identifies the earlier baseline used by the seed inventory while the native delta is reconciled.
Run `bun parity-status.ts --require-complete` to enforce the inventory prerequisites and surface unresolved original and changed selectors. Verify the package gates, fresh locked runs and aggregate audit before closing the goal.
Run `bun parity-status.ts --missing-historical` to list historical execution case IDs that lack a matching current execution verdict.

The native baseline records how the scoped upstream suites ran at the pinned revision. Its census lists Rust harness outcomes, Wasm snapshot fixtures, and the embedded Starstream test entries they exercise. [Native baseline](docs/native-baseline.toml) · [Native test census](docs/native-test-census.toml)
Run `bun native-census.ts <static-log> <runtime-log> [--boundary-log <path>]` to reconstruct the census from saved native test logs and the snapshot files.
Run `bun upstream-presence.ts --show-missing` to audit registered upstream cohorts and list cases with missing inputs or evidence.
Use `--json` for the same counts and case records in machine-readable form.

## Batched verification

Group coverage, patterns, negative cases, and mutations by corpus and definition.
Use one mutation list for a related batch and one writer per corpus lock.
Keep provisional evidence after specification edits until the next decision or verification checkpoint needs a fresh run.

For a new mutant, start with the case most likely to expose the change.
`run --only MUTATION --full --program CASE` limits mutant execution to the selected cases and leaves the lock unwritten.
Repeat `--only` and `--program` to check a batch with overlapping likely witnesses in one invocation.
KINK still judges the corpus baselines for this command, so reuse the corpus cache.
For a surviving candidate, preserve the scoped outcome and widen the search when it helps resolve the result.
Use the ordinary batch run to record the kill results.
KINK tries each saved killer first while that case still detects the change.

```sh
bun progress.ts run "$PACKAGE" "$CORPUS" coverage --tier 1
bun progress.ts run "$PACKAGE" "$CORPUS" query
bun progress.ts run "$PACKAGE" "$CORPUS" run --baselines-only
bun progress.ts run "$PACKAGE" "$CORPUS" run --only "$FIRST_MUTATION" --only "$SECOND_MUTATION" --full --program "$CASE"
bun progress.ts run "$PACKAGE" "$CORPUS" run
```

Negative cases use the appropriate rejection or forbidden-outcome observation.
Tier 1 coverage is a diagnostic pass. Use the default coverage tiers for a locked coverage checkpoint.
Use locked runs at integration and final verification checkpoints.
The [progress report](docs/progress.html) tracks the three gates and the scoped run receipts.

## Compiler diagnostic snapshots

The [diagnostic inventory](docs/compiler-diagnostic-inventory.toml) records compiler error families and their fixtures.
The [compiler diagnostic flow](typecheck/diagnostics-kink/FLOW.toml) sends fixture bytes to the native compiler through a typed KRS input definition.
The oracle runs the normal module loading, typechecking, Wasm code generation, and component build pipeline.
Fixtures with `workspace = true` compile contract entries in dependency order, as the workspace build does.
The snapshot records the compiler's ordered diagnostic identifiers and its rendered text, including emitted labels, help, and related diagnostics.
The renderer uses fixed-width, uncolored output and fixture paths rooted at `/fixture`.

The compiler diagnostic inventory has the following results.

| Phase | Covered / reachable | Excluded |
| --- | ---: | ---: |
| Parser | 17 / 17 | 1 |
| Module loading | 5 / 5 | 0 |
| Typechecking | 77 / 77 | 4 |
| Wasm imports | 5 / 5 | 0 |
| Wasm code generation | 11 / 11 | 21 |
| Component build | 8 / 8 | 3 |

The typechecking count includes 57 emitted codes and twenty additional obligations for diagnostic context, ordering, and source attribution.
One Wasm import fixture covers both its type error code and its underlying import diagnostic, so 122 snapshots cover 123 obligations.
The inventory groups payload substitutions under the same error code or message template.
It records additional obligations where a change of phase, reported span, error order, or reported cause changes what the user can learn from the error.
The exclusions cover unconstructed error kinds, defensive lowering checks, and failures that occur before an internal diagnostic can reach the compiler's output.
Warnings, CLI usage and filesystem environment errors, compiler panics, runtime traps, and the validator's full message catalogue are outside the inventory.

From the workspace, build the native oracle and run the locked diagnostic comparison.

```sh
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
"$KRS" kink compare --corpus typecheck/diagnostics-kink --locked --output text
bun typecheck/diagnostics-kink/audit.ts
```

The audit checks declared type error codes, parser test and custom-error coverage, module and Wasm-import error kinds, and code generation and component diagnostic templates against the compiler source.
It validates each recorded witness, snapshot, and locked rejection.
During the inventory buildout, `bun typecheck/diagnostics-kink/audit.ts --progress` reports open entries and still checks recorded evidence.
After adding or intentionally changing a fixture, capture its snapshot with `"$KRS" kink accept --corpus typecheck/diagnostics-kink --projection diagnostics --only CASE_ID`.
Review the rendered output and then run the comparison without `--locked` to refresh its lock.
For Wasm fixture changes, keep the source beside the binary and regenerate with `wasm-tools parse` for component text or `wasm-tools component embed` for a core WAT module plus WIT metadata.
