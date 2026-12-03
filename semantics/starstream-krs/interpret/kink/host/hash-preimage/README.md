# Original hash-preimage tests

The three cases use the original `starstream-to-wasm/tests/inputs/require_hash_preimage.star` source and its prebuilt `sha256lib.wasm`. The fixture places the binary at the path reached by the original relative import. The source graph retains the binary bytes, and the checker derives the callable export from its binary WIT metadata.

The generator creates a KINK case for each request prefix. The patterns check the expected operand, artifact identity, exported name, reply ID, and result type against one interpreter build. Bun executes the same core Wasm binary to supply each reply. The native peer runs the original source and library through Starstream and Wasmtime.

The peer compares guest completion, application events, dropped state, and output method digests. The matching test consumes the returned UTXO. The nonmatching test reaches the explicit source error, which native Wasmtime observes as an `unreachable` instruction. The alive test retains the UTXO and its `consume` method. A scoped release run of the pinned native snapshot harness matched all three recorded test blocks.

Run from `semantics/starstream-krs/` with `KRS`, `wasm-tools`, and the native SHA fixture available. Set `STARSTREAM_UPSTREAM_SHA256LIB` to use a specific copy of the library.

```sh
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun interpret/kink/host/hash-preimage/generate.ts
"$KRS" kink emit --corpus interpret/kink/host/hash-preimage
bun progress.ts run interpret interpret/kink/host/hash-preimage compare --locked
bun progress.ts run interpret interpret/kink/host/hash-preimage query --locked --no-explain
```
