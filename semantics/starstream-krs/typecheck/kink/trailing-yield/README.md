# Trailing comma in yielded ABI lists

The syntax parser retains a trailing comma on the last ABI.
The checker checks that terminal ABI through the existing yield planner.
The checked ABI list keeps the source order.

The exact pinned `trailing_commas_everywhere` selector shares its source with the syntax corpus.
Controls cover a single trailing ABI, a trailing last ABI in a two-ABI list, an equivalent list without a trailing comma, and denial of an undeclared trailing ABI with native E0047. [Source AST corpus](../../../syntax/kink/trailing-commas/README.md)

A separate scratch probe yields a known ABI that the UTXO does not implement.
Native checking and core emission accept that source, and KRS reports `unavailable-yield-abi`.
The native checker marks the implementation requirement as a TODO. Runtime behavior for a call through that yield remains open. [Native yield checking](../../../../../starstream-compiler/src/typecheck/infer.rs#L3675)

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun progress.ts run typecheck typecheck/kink/trailing-yield compare --locked
```
