# Boolean tuple fallback shadowing

Both snapshots use `tuple-fallback-outer-shadow.star` with the argument `0`.
The checked KRS guest reads the outer local and returns 9. Frozen Starstream Core Wasmtime returns 0 at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The source digests and call arguments agree. The different results have independent required snapshots.

The fallback is checked in the parent scope before installing success bindings.
The [record fallback observations](../../variant-let-else-shadow/README.md) describe the corresponding mismatch between the native checker's scope and the generated code.

Use the same frozen Core observer as the [guest comparison corpus](../README.md).

```sh
leaf=interpret/kink/boolean-tuple-let-else/shadow
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
