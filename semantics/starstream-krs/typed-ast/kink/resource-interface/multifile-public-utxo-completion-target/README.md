# Original multifile public UTXO constructor and declared storage

This leaf uses the original `public_utxo` workspace from `starstream-to-wasm/tests/snapshots.rs::multifile`. Both observers verify the two source files against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` and select `main.star` for the component entry.

| Fact | Observed |
| --- | --- |
| Nominal constructor result | `counter.star::Counter` |
| Constructor | `new()` with zero explicit parameters |
| Declared storage | Empty |

KRS joins the checked `run` call’s resolved constructor and nominal result to the provider’s checked declaration. The pinned observer joins the checked import to the native provider declaration. It reads the static constructor on both actual Wasmtime interfaces and verifies that each returns an owned handle to the distinct `utxo` resource declared by that interface. It verifies the extra export parameter is the standard owned UTXO context before removing that transport parameter from the logical projection.

The storage comparison reads declarations from the two checked artifacts. The exact source has no fields, so it tests absence of declared fields. The native component separately exports a storage record with three lowered `i32` fields named `yield`, `yield1` and `yield1-v1`. These are continuation state in this fixture. The physical record stays outside semantic equality.

The native `upcast` metadata borrows the concrete resource declared by `starstream:self/counter` and yields an owned `utxo` declared by `starstream:std/builtin`. The original source uses the concrete receiver without coercing it to `Utxo`. Its checked artifact therefore supplies a nominal constructor result identity and no upcast expression. The native helper appears in a separate observation. The explicit language upcast has separate checked cases in `typecheck/kink/name-resolution/cross-contract-upcast`. The existing public method and event leaves retain their own observations. The full WIT and native transport layout stay outside semantic equality.

From `semantics/starstream-krs`, build the observer from a prepared pinned source archive with cached native dependencies. The comparison requires the binary and its attestation.

```sh
leaf=typed-ast/kink/resource-interface/multifile-public-utxo-completion-target
export STARSTREAM_PUBLIC_UTXO_INTERFACE_NATIVE=/absolute/path/to/observer-output
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_PUBLIC_UTXO_INTERFACE_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```

To inspect the native-only fields and upcast metadata, run the same observer directly over the original workspace.

```sh
"$STARSTREAM_PUBLIC_UTXO_INTERFACE_NATIVE/observe-public-utxo-interface" \
  ../../starstream-to-wasm/tests/multifile/public_utxo main.star counter.star
```
