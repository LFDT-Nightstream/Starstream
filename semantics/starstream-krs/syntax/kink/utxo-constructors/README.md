# UTXO constructor syntax

UTXO constructors use the ordinary resource-function production under the `main` modifier, as token lifecycle declarations do under `mint` and `burn`.
The source AST keeps the function name, parameter visibility and order, optional written result, and body.

This corpus compares 25 acceptance results and 16 normalized source ASTs against Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
It covers empty constructors with and without formals, explicit unit and aggregate results, contextual `main` as a function name, ordered resource members, and nine malformed neighbors.
The three original sources come from `utxo_with_public_methods`, `token_with_mint_burn`, and `public_modifier_rejected_on_main_function` in the upstream parser corpus.

The pinned parser admits written constructor results.
The native checker accepts the tested empty constructors and rejects resolved explicit results with E0043.
Its constructor registration resolves parameter types followed by the result type, so the two unknown-annotation controls report E0011 before the constructor body is checked.
The corpus labels these as source acceptance and AST comparisons.

Both source patterns hit.
The focused mutation run distinguishes the required role modifier and an empty constructor body.
For the script-modifier mutant, the malformed case reparses and the mutant alone reaches the KINK `unsupported-claims` boundary. The admitted source kills that mutant.

Use the corresponding built native AST oracle, or set `STARSTREAM_NATIVE_AST_ORACLE` to a pinned observer.
From `semantics/starstream-krs`:

```sh
krs kink compare --corpus syntax/kink/utxo-constructors --jobs 2 --locked
krs kink query --corpus syntax/kink/utxo-constructors --locked
krs kink run --corpus syntax/kink/utxo-constructors --compile-workers 2 --jobs 2 --locked
```

[Case counts and witnesses](evidence.toml)
