# Structured module-checker diagnostics

This corpus reuses the original compiler test workspaces for nine file-backed variants and includes focused controls.
The peer compares the reporting module, the diagnostic variant, and the offending source name. [Original assertions](../../../../../../starstream-compiler/src/typecheck/tests.rs) · [Original fixture inputs](../../../diagnostics-kink/upstream/FLOW.toml)

| Original assertion | Diagnostic in `main.star` |
| --- | --- |
| Prelude type cannot be imported from a helper | `UnknownImportName(i64)` |
| A helper does not re-export its WIT import | `UnknownImportName(blockHeight)` |
| A module does not re-export a path import | `UnknownImportName(leaf)` |
| Duplicate path namespace aliases fail | `NamespaceAlreadyDefined(ns)` |

The native observer reads the compiler's typed diagnostic from the original workspace.
The KRS observer reads the diagnostic emitted at the graph checker's linker rejection.
The aliased import reports the requested export name `i64`.
The WIT case checks its helper against the checked signature from the native Cardano WIT file. [Native diagnostics](native.rs) · [KRS diagnostics](observe.ts)

## Namespace aliases and enum imports

The native compiler registers imports in source order. It resolves each WIT interface before binding the local namespace. A duplicate alias fails even when both imports target the same interface.
A named enum import binds its type slot before its namespace slot. Both bindings use the local alias. A named record can share its spelling with a WIT namespace.
Native probes also accepted variant access through an enum alias and a runtime call through a Cardano namespace alias. [Native import registration](../../../../../../starstream-compiler/src/typecheck/infer.rs) · [Native namespace environment](../../../../../../starstream-compiler/src/typecheck/env.rs)

| Original fixture | First diagnostic |
| --- | --- |
| `named_enum_import_and_namespace_import_collision/1` | `main.star` reports `NamespaceAlreadyDefined(Color)` after the WIT import. |
| `named_enum_import_and_namespace_import_collision/2` | `main.star` reports `NamespaceAlreadyDefined(Color)` after the named enum import. |
| `named_enum_import_and_namespace_import_collision/3` | `main.star` reports `TypeAlreadyDefined(Color)` on the second enum import. |
| `helper_import_error_does_not_panic_importers/1` | `helper.star` reports `NamespaceAlreadyDefined(ns)` first. Native then reports `UnknownImportName(add)` in `main.star`. The original assertion checks the helper diagnostic. |

Both peers compare the first structured diagnostic covered by this corpus. The ordered recovery corpus checks both diagnostics from the original helper and importer. [Ordered comparison](../module-recovery/README.md)
The positive controls resolve `ledger::PublicKey` in a script parameter and construct `Shade::Red` in a local binding typed with the imported enum alias.
The enum control also imports a WIT namespace under the enum's original spelling.
The nested-call control resolves `h::Choice::Picked(1)` and checks the imported enum annotation and variant payload in the ordinary body planner.
Qualified runtime calls and enum-valued script results still need checker support. [WIT type control](fixtures/type-through-wit-alias.star) · [Enum alias control](fixtures/enum-variant-through-alias.star) · [Nested variant control](fixtures/nested-variant-through-module.star)

## Named record import

The record control reuses the complete upstream `defs.star` module from `module_exports_all_local_definition_kinds`.
It imports `Point` as `Position` and uses that name in both a local annotation and a record constructor. It initializes `x` through the imported helper and reads the field in the scalar result. [Record control](fixtures/named-record-through-module.star)

## Named ABI import

The ABI control imports `Events` as `Capability` from the original `defs.star`. The checked probe contains method `tick`, and its true branch calls the dynamic ABI method `tick()` on the same receiver.
The collision control requires `TypeAlreadyDefined(Kind)` when an ABI and a record use the same local type name.
The bridge control checks that a named ABI import is private to the importing module.
Imported ABI implementation and yield still need the UTXO checker's imported signature registry. [ABI control](fixtures/named-abi-probe.star) · [Checked artifact assertions](verify-abi-probe.ts)

## Named event and effect imports

The alias control imports `Ping as Signal` and `Ask as Query` from the original `defs.star`.
The checked emit retains the `defs.star` event declaration `Ping` and its disclosed `i64` argument. The checked raise retains the original `events/ask` identity, zero arguments, and `i64` result.
The bridge control checks that an imported effect does not become a local export. [Event and effect control](fixtures/named-event-effect.star) · [Checked artifact assertions](verify-event-effect.ts)

## Named concrete token import

The token control imports `Coin as Currency` from the original `defs.star`. It calls `Currency::create()`, assigns the result to a local annotated `Currency`, and attaches the token to a `Counter` instance.
The checked call retains the original mint target `defs.star` `Coin::create`. Its result, the local annotation, and the checked attach receiver all retain the original `Coin` declaration. [Token control](fixtures/named-token-import.star) · [Checked artifact assertions](verify-token-import.ts)

## Tuple variant patterns

The complete original all-local-definition-kinds workspace now passes both checkers, including its nested matches with `Color::Rgb(v)` arms. The original Rust assertion requires successful checking of that workspace. [Original assertion](../../../../../../starstream-compiler/src/typecheck/tests.rs) · [Original script](../../../diagnostics-kink/upstream/fixtures/module_exports_all_local_definition_kinds/1/main.star)
The multi-field control binds the first and third fields in `Reading::Sample(first, _, last,)`. The wildcard creates no local and preserves the following field's index.
Too few or too many fields produce native `E0024` and KRS `enum-payload-mismatch`. A repeated name in the same pattern produces native `E0002` and KRS `duplicate-local`.
The checker supports flat name and wildcard fields. Nested patterns within a tuple field remain unsupported. [Multi-field control](fixtures/tuple-variant-pattern.star) · [Checked artifact and negative assertions](verify-tuple-variant.ts)

## Module recovery ownership

The body checker now resolves the local `Option<i64>` result annotation in the original nested prelude case and reports the missing `Option` namespace under the imported module alias. The diagnostic carries the offending name from ordinary qualified-call resolution through body checking. [Ordered module diagnostics](../module-recovery/README.md)

Native `typecheck_modules` visits modules in dependency order and accumulates diagnostics with their module IDs.

| Failed stage | Exports available to downstream imports | Native evidence |
| --- | --- | --- |
| Import registration | An empty namespace for that module | `helper_import_error_does_not_panic_importers/1` reports a duplicate namespace in the helper and then a missing `add` in the importer. |
| Declaration registration | The entries registered so far, including successful declarations after the failed one | A dependency declaring `fn broken() -> Missing { 0 }` then `fn kept() -> i64 { 1 }` reports `E0011`. A downstream import of both names also reports `E0037` for `broken`, after resolving `kept`. Native skips that dependency's bodies. |
| Body checking | The complete declared export namespace | `module_body_error_keeps_local_exports_without_leaking_prelude/1` resolves `broken` and rejects the prelude import `i64`. |

The clean KRS change is to retain three artifacts through the dependency-ordered fold. The module owns its declared export namespace, its stage-tagged diagnostics, and its checked definitions under construction.
Link imports against each dependency's declared namespace. Register local declarations once to produce binding identities and per-declaration signature results. Check the bodies only when the declaration pass completes for that module, using those resolved signatures.
The body recovery comparison covers the original body-error workspace, a valid consumer of the broken helper, multiple body diagnostics, and a successful graph. The KRS checker tags callable and test body failures where `BodyCheck` produces them. It retains the registered exports, discards the failed module's definitions, and exposes the ordered diagnostics while preserving the first refusal. [Module recovery comparison](../module-recovery/README.md)
The callable declaration pass now carries successful bindings and signature diagnostics separately. Six focused comparisons check partial publication, including an importer that uses a callable registered after a bad signature. Aggregate and resource-member registration remain open. [Callable signature recovery](../module-signatures/) · [Native declaration recovery panic](../../../../docs/semantics-review.md#native-declaration-recovery-panic)

From `semantics/starstream-krs`, with `KRS` configured:

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
"$KRS" kink compare --corpus typecheck/kink/name-resolution/module-diagnostics --locked
bun typecheck/kink/name-resolution/module-diagnostics/verify-abi-probe.ts
bun typecheck/kink/name-resolution/module-diagnostics/verify-event-effect.ts
bun typecheck/kink/name-resolution/module-diagnostics/verify-token-import.ts
bun typecheck/kink/name-resolution/module-diagnostics/verify-tuple-variant.ts
```
