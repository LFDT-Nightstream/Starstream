# Checked calls to imported Wasm

A checked `Callee::Wasm` carries the artifact identity and the exported name. The interpreter queues that target through its request and reply interface and preserves both names in the guest trace. WIT host imports use the same reply validation and retain their separate target shape.

The small checked caller isolates this handoff. The generator executes the actual prebuilt `sha256lib.wasm` using Bun's WebAssembly API to obtain typed reply values. The comparison passes the same operands and binary to Wasmtime. The two exact unsigned results are `7822571921862525892` and `17826543805918870588`. The latter crosses the signed 64-bit boundary.

Four locked patterns cover the pending artifact and export request, the unsigned return, refusal of the wrong request ID, and the trap for a reply of the wrong type. The separate [original source corpus](../hash-preimage/FLOW.toml) exercises the full module graph and checker before invoking the embedded tests.

The pending request and unsigned return cases catch two mutations. One swaps the artifact identity with the export name. The other checks the reply as a signed integer.

From `semantics/starstream-krs/` with `KRS`, `wasmtime`, and the native SHA fixture available:

```sh
bun interpret/kink/host/compiled-wasm/generate.ts
"$KRS" kink emit --corpus interpret/kink/host/compiled-wasm
bun progress.ts run interpret interpret/kink/host/compiled-wasm compare --locked
bun progress.ts run interpret interpret/kink/host/compiled-wasm query --locked --no-explain
bun progress.ts run interpret interpret/kink/host/compiled-wasm run --full \
  --program generated/await-reply.toml --program generated/hash-two.toml
```
