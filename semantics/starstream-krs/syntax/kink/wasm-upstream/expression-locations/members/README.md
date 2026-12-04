# Atomic expression locations in original tests and UTXO bodies

The eight sources are unchanged inputs to `starstream-to-wasm/tests/snapshots.rs::inputs` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The pinned native observer reads ordered bodies from the entry module's source AST. The KRS observer uses typed parser occurrences and Definition IR field roles. It retains the raw paths for inspection.

The projection covers 30 owner rows and 61 atom occurrences across 12 embedded tests, six UTXO constructors, two public methods, and ten ABI methods.
It identifies each test by its zero-based ordinal among tests and optional description. UTXO owners retain the declaration ordinal among UTXOs, the part ordinal including storage, the callable kind and name, and the ABI name and method ordinal where applicable.
An empty atom list still occupies its owner's position. For example, `events.star` includes both named tests, and `utxo_impl_abi_err.star` keeps the fourth UTXO's method distinct from earlier bodies. That file is admitted by the parser and rejected by the checker.

The observer walks call arguments and computed receivers as expressions. It excludes direct callee names, declaration identifiers, binders, assignment targets, and field selectors from the read projection.
In `utxo_storage.star`, the assignment target and the matching read of the same storage slot are separate parser fields.
In `effect_recursion.star`, the anonymous test preserves the source order of literal occurrences in nested subjects and handlers.

A byte-verified probe of all 40 original single-file inputs found 24 with no scoped owner and eight with scoped owners but no selected atoms.
The linked `require_hash_preimage.star` case stages the pinned SHA-256 Wasm library for native module loading. Its two reads of the contextual identifier `utxo` retain their source locations within separate call arguments. The `error` expression contributes no selected atom.
The selected originals have no private method with a selected atom. An independent scratch control exercised a private method containing a read and literal. Token-owned bodies, compound ranges, and padded expression envelopes remain outside this comparison. [Top-level expression comparisons](../README.md) · [Source origins](../../../../../docs/krs-typed-source-origins.md)

Run from `semantics/starstream-krs` with the configured pinned `KRS` executable.

```sh
owner=syntax/kink/wasm-upstream/expression-locations
leaf="$owner/members"
scratch=$(mktemp -d)
cargo build --locked --manifest-path syntax/provenance/Cargo.toml --target-dir "$scratch/build"
"$KRS" emit-k --package starstream-syntax --definition parse --ir --output "$scratch/parse"
bun typecheck/kink/upstream/checked-facts/build-native.ts "$owner/native.rs" "$scratch/native"
export STARSTREAM_KRS_LOCATED_PARSER="$scratch/build/debug/starstream-located-parser"
export STARSTREAM_KRS_PARSE_IR="$scratch/parse/definition-ir.json"
export STARSTREAM_NATIVE_EXPRESSION_LOCATIONS="$scratch/native"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```

The KRS bridge's `--member-expression-leaves` view outputs the structured owners and raw occurrence paths with their byte ranges.
