# ABI imports

The required peer compares admission of the exact two-module workspace with `import { Capability as Selected }`.
The consumer takes and returns `Selected` and resolves a method on an ABI-typed parameter.
The checked type uses the provider's declaration identity.

The required namespace case checks the same declaration through `Provider::Capability`.
The linker brings the method catalog into the checking scope by declaration identity. A same-named local ABI has a separate method catalog, and a bare provider type is still hidden.
All four cases use the ordinary source module graph, with `provider.star` as a companion input for the native checker.

Set `KRS` and `STARSTREAM_NATIVE_ORACLE` to the configured executables. Run from `semantics/starstream-krs`.

```sh
corpus=typecheck/kink/upstream/diagnostics/abi-values/imports
bun "$corpus/generate.ts"
"$KRS" kink emit --package starstream-typecheck --definition graph --corpus "$corpus"
"$KRS" kink compare --package starstream-typecheck --definition graph --corpus "$corpus" --jobs 1 --locked
bun "$corpus/verify-identities.ts"
```
