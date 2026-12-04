# Original public UTXO method interfaces

This leaf uses the exact `multifile/public_utxo` source files from Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The checked projection reads all public methods owned by the UTXO definition in `counter.star`. The component projection reads the two counter interfaces from the real native component using Wasmtime.

On import `starstream:self/counter` and export `counter`, the native observer identifies each interface’s declared `utxo` resource by Wasmtime type identity.
It requires distinct resource types on the two sides and verifies that each method’s first parameter borrows the resource declared by its own interface before comparing the normalized signatures.
The two sides each expose `value` with zero explicit parameters and one `i64` result.
The checked owner is `counter.star::Counter`.

Compiler-generated storage, context, constructors, upcasts, and physical WIT are outside this comparison.

From `semantics/starstream-krs`, use a prepared exact-pin archive and the existing snapshot target cache.

```sh
leaf=typed-ast/kink/resource-interface/multifile-public-utxo
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive
"$KRS" kink compare --corpus "$leaf" --locked
```

`STARSTREAM_NATIVE_PUBLIC_UTXO_RESOURCE_ORACLE` selects an existing observer with a matching provenance sidecar.
