# Statement sequencing and terminal tuple bindings

This corpus compares source acceptance for 24 cases and the normalized AST for the 15 admitted cases against Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The inputs include a terminal `resume;`, a following statement or tail expression, nesting in a loop, and repeated resumption statements.
The mutable tuple cases cover ordinary, nested, trailing-comma, continuing, typed, and public bindings.
Nine malformed inputs exercise the separators, initializer, tuple arity, and modifier order.

`ResumeThen` preserves the remaining body after the semicolon.
`LetMutableProductLast` preserves an unannotated mutable tuple pattern and initializer at the end of a body.
The native AST adapter projects the parsed statement sequence into those constructors.
The AST patterns check each constructor directly.
Both comma-delimiter mutations have an admitted witness and a malformed witness.

The source artifact includes syntax that native checking can reject.
Continued `resume` needs to check the remaining source in the same lexical scope even though resumption terminates the runtime path.
Terminal mutable tuple declarations need the existing destructuring check with an empty continuation.

Use the built native AST oracle with the corresponding projection, or set `STARSTREAM_NATIVE_AST_ORACLE` to a pinned parser observer.
From `semantics/starstream-krs`:

```sh
krs kink compare --corpus syntax/kink/body-sequencing --jobs 2 --locked
krs kink query --corpus syntax/kink/body-sequencing --locked
krs kink run --corpus syntax/kink/body-sequencing --compile-workers 2 --jobs 2 --locked
```

[Case counts and witnesses](evidence.toml)
