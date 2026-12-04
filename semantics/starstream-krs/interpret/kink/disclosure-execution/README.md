# Disclosure in original scalar executions

This leaf compares guest observations at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The adapter checks the embedded fixture bytes against the original Wasm snapshot source.
It also checks both constructor fixtures against the original inline checker tests, removing only their common Rust indentation.

| Original source or selector | Value flow | Compared observation |
| --- | --- | --- |
| `storage_assignment_from_private_local_with_disclose_ok` | Write `disclose(w)` from a private local into storage | Terminal `multiplier` is `7` for `(3, 4)` and `-5` for `(-8, 3)` |
| `storage_assignment_from_public_local_without_disclose_ok` | Disclose the sum when binding `w` as public, then write the already-public local directly | Same two terminal `multiplier` values |
| `utxo_public.star`, “Storage updates and public resume across three yields” | Update stored `count` with `disclose(count + x)` across three continuations | Ordered `Observations::Value` payloads `15`, `122`, `1130` |

The two constructors are executed directly from the unmodified sources, without inserted getters, wrappers or yields.
The KRS peer reads the retained terminal checkpoint after the constructor completes.
Wasmtime calls the actual exported constructor and reads the retained resource through its storage export.
The embedded case uses the native test export label and the KRS checked test ordinal.

These are value-flow observations. The separate [checked storage disclosure leaf](../../../typecheck/kink/upstream/checked-facts/storage-disclosure/README.md) identifies where disclosure occurs and how each storage operand resolves.
The [public disclosure diagnostic corpora](../../../typecheck/kink/upstream/diagnostics/public-disclosure-order/README.md) cover visibility checks, warning order and errors.
The peers do not compare a runtime visibility tag, native storage transport, or other erased resource capability behavior.

From `semantics/starstream-krs`, build the narrow observer from a prepared pinned archive with cached native dependencies.
The comparison requires the observer and its attestation.

```sh
leaf=interpret/kink/disclosure-execution
export STARSTREAM_DISCLOSURE_EXECUTION_NATIVE=/absolute/path/to/observer-output
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_DISCLOSURE_EXECUTION_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
