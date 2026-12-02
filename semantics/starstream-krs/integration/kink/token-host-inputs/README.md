# Token callbacks with host-provided inputs

Both cases use the unchanged `token_attach.star` source and the two coordination-script entries from the pinned native tests. [Native Rust selectors](../../../../../starstream-runtime/tests/token_attach.rs) · [Shared source](../../../../../starstream-to-wasm/tests/inputs/token_attach.star)

The native observer prepares two `Holder` instances for `move_token` and invokes the real host mint plus one `Holder` constructor for `attach_any`.
The KRS observer starts at the script boundary with the corresponding suspended holders and, for `attach_any`, a detached `MyToken` with `attached = 0`.
The fixture assigns local handle identities to these inputs.
Both observers check completion and compare ordered token events.
The KRS observer also checks that no effect scopes remain, while the native observer checks the original instance and effect stacks.
Comparing host-side construction and minting remains a separate assertion.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.
Set `STARSTREAM_NATIVE_ORACLE` to use an independently built pinned observer.

```sh
bun progress.ts run integration integration/kink/token-host-inputs compare --locked --jobs 2
```
