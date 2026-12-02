# Path namespaces and concrete UTXO calls

The named-import case reproduces the exact pinned `starstream-to-wasm/tests/multifile/public_utxo` workspace at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The namespace case changes only the import and constructor spelling.
The original provider is shared without modification.
The parameterized control sends `7` to the remote constructor and `2` to the remote method.
Each positive comparison checks normal completion and the ordered scalar event `observations/value(42)` against pinned native Wasmtime.
The native adapter reads the actual qualified events and uses the selected embedded test's identity to express them in the guest event shape.

The generator independently checks the imported edge, declared UTXO, constructor, method, and resource return type in the KRS checked graph.
The KRS queries require the corresponding constructor and method instance events and the resource's declared owner after execution.
The parameterized query also checks both argument lists.
The two-owner query requires separate `Counter` instances owned by `counter.star` and `south.star`, their own method dispatches, and the final event `75`.

## Native two-owner discrepancy

The exact files joined by `fixtureInputs("two-owners")` pass native source checking.
Pinned component code generation panics at `starstream-to-wasm/src/component_encoder.rs:300:9` on `self.imported_interfaces.insert(name.to_owned())`.
The snapshot preserves the compiler failure independently of the KRS query on those same bytes.

The original bytes supplied by the two-owner fixture have these SHA-256 digests.

| File | SHA-256 |
| --- | --- |
| Entry from `two-owners.star` | `e96a165de9103aaca1438a54f562df8d7e59df587f9febb4c08f1254dd0a4d43` |
| `counter.star` | `6a524956a89d24b7263c9cdb46e4073d7c07e15de447f3c9e77c27aca0483559` |
| `south.star` | `613fa7f7cbbf4b8f6a9559e723616aff8dde3e653aa27ff688837a9718482630` |

The comparison counts this as a native diagnostic observation.
Native guest execution is observed only for the three positive cases.

## Hidden unqualified name

[The negative source](fixtures/hidden.star) imports `Resources` and tries to call bare `Counter::new().value()`.
The alias leaves the bare `Counter` type hidden. The scoped checker comparison agrees on E0017 for the original call, a grouped receiver, and a call with arguments. [Receiver diagnostics](../../../../typecheck/kink/name-resolution/qualified-receiver-diagnostics/README.md)

## Replay

Run from `semantics/starstream-krs` with KRS and the pinned native `--embedded-test` observer available.
The generator uses the canonical checker and verifies the original workspace files against the pinned Git blobs.

```sh
export STARSTREAM_KRS_DIR="$PWD"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
peer="$PWD/interpret/kink/graph/qualified-utxo"

bun "$peer/generate.ts"
"$KRS" kink emit --corpus "$peer"
"$KRS" kink compare --corpus "$peer" --lock "$peer/kink.lock" --locked --jobs 2
"$KRS" kink query --corpus "$peer" --lock "$peer/kink.lock" --locked
```

`STARSTREAM_NAMESPACE_UTXO_ORACLE` can select a build of the existing embedded-test observer at the pinned Starstream revision.
The locked comparison uses the existing `starstream-pinned-token-output-oracle` executable built from that archive.
Its embedded-test entrypoint reads the workspace and ordered scalar events from the request.
To regenerate the native diagnostic snapshot, run `krs kink accept --corpus "$peer" --projection native-duplicate-utxo-interface`.

The three native guest observations and the separate native compiler diagnostic each have a corresponding KRS ownership query.
