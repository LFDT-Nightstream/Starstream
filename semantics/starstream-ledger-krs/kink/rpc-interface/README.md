# Ledger RPC interface derivation

This facet derives the public UTXO RPC signatures used when the ledger publishes a Starstream component. The input is an ordered inventory of top-level resource instances and methods from a validated component. The output is an ordered inventory of freestanding functions for each instance or one error identifying the rejected member.

The component decoder identifies the `utxo` resource export and marks the implicit receiver separately from the explicit parameters. Both carry their component types and resource identities. Derivation drops that receiver, checks the method mode, then checks the explicit parameters in declaration order and the optional result. Booleans and the four signed and unsigned integer widths can appear alone or inside options, results, and tuples. Both result branches independently admit an absent payload. Handles and the remaining component types fail derivation. The first method error clears all accumulated public interface data.

The [KINK projection](FLOW.toml) compares the `rpc` cell with a native ledger observer at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

| Native selector | Compared observation |
| --- | --- |
| `rpc_get_utxo_wit` | The ordered `counter` methods `get` and `set` are freestanding. Their explicit parameter names, parameter order, nested types and results equal the decoded native RPC WIT. |
| `publish_unsupported_utxo_method` | A compiler-accepted `link(other: Utxo)` produces a rejection of the `other` parameter during interface derivation. The component inventory carries the imported `starstream:std/builtin.utxo` handle in `other`. |

The directly observed native `utxo_wits` result also produced the exact textual WIT used in the original positive assertion and 182 bytes of encoded WIT. The native unsupported-parameter error matches the cause inside the original publication error. The structured KINK projection leaves pretty-printing, encoding, publication error wrapping, ledger state, output lookup, and HTTP response behavior to their own boundaries.

The two original cases kill the targeted mutations for accepting an explicit resource handle and dropping explicit parameters. Tier 1 recorded 48 of 85 coverage obligations for this corpus.

## Native observation and transport

The exact Starstream sources come from the pinned ledger tests and compile with the pinned native compiler and emitter. The Bun adapter uses the structured `wasm-tools component wit --json` interface for those compiler-produced components. It checks the implicit receiver and preserves the explicit borrowed handle as a different resource. The adapter regenerates the component inventory from the binary supplied to the native observer and checks it against the exact KINK input before running the pinned policy. The positive comparison decodes the separately returned native WIT component. The negative comparison translates the native policy's contextual error into its component instance, method, and parameter fields.

The typed inventory can come from a component validator that exposes ordered top-level exports and validated resource identities.
The leaf decoder covers these compiler-produced fixture components.
Async methods, unsupported results, failures in later instances and unusual decoded exports have no native comparison in this corpus.

## Reproduction

Run from `semantics/starstream-ledger-krs` with `KRS` and `wasm-tools` configured.
Use the prepared archive of the pinned Starstream revision from the [native core census](../../../starstream-krs/docs/native-baseline.toml).

```sh
leaf=kink/rpc-interface
bun "$leaf/build-native.ts" /path/to/pinned/Starstream
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --lock "$leaf/kink.lock" --locked
```

The builder reads the original ledger policy, its build script, and its supporting WIT directly from the pinned Git revision.
It compiles those sources unchanged with the pinned dependency versions using the archive's Cargo target.
The existing native compiler builder verifies the archive's compiler sources before generating the two components.
The builder also checks the source fixtures and the observed native policy text against the original tests.
Binaries, component files, and captured observations are generated under the ignored `generated/` directory.
