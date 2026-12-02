# Ordered imports and declaration recovery

The corpus checks that named WIT and path imports enter one scope in source order.
The first missing import identifies the WIT name or the path export according to which import appears first.
A WIT type alias and a path type alias with the same name report a structured type collision in both orders.
The control with distinct aliases uses both types in a local record.

Callable and nominal type declarations report structured signature diagnostics through the same source-order registry.
Three dependency cases preserve healthy later callable exports, withhold failed definitions and avoid re-exporting a prior ABI import when a local declaration clashes with it.
A mixed local case requires the earlier callable error to precede the later reserved ABI name.

The pinned native peer at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` supplies the first structured import diagnostic or the ordered declaration error codes and source modules.
The KRS observer also checks declaration names, provisional module bodies and callable publication directly.

Run from `semantics/starstream-krs` with the local `KRS` binary, `wasm-tools` and the pinned `STARSTREAM_NATIVE_ORACLE`.

```sh
leaf=typecheck/kink/name-resolution/ordered-import-recovery
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
