# Unicode whitespace in source layout

Starstream's pinned native parser uses Chumsky's character whitespace classification.
The source parser now declares the 25 Unicode `White_Space` characters in its scanner layout.
This adds 16 characters to the nine in the previous K default.
The two existing comment regexes retain their exact spelling and priority.
The layout belongs to the `parse` facet that consumes Starstream source files.
[Source layout](../../../src/parse.rs) · [Pinned admission evidence](PROVENANCE.toml)

The exact cases compare admission and normalized AST across declaration boundaries, parameter lists, division and comments.
They retain an ASCII quoted-token control and the original shebang followed by a declaration.
Three rejected controls exercise a zero-width space, a split return arrow and an unterminated block comment.
The quoted Unicode source is compared in the UTF-8 corpus, where both parser peers must succeed and return the same token bytes.
The direct typed-Wasm check also observes the full token.
[Quoted UTF-8 comparison](../../quoted-line-endings/utf8/README.md)

The source-file admission gate still needs the typed source extent and shebang position.
The whitespace scanner now skips a nonbreaking space in a layout-only file, so that file exhibits the same existing admission difference as an ASCII whitespace-only file.
Line-comment termination at CR and U+2028 keeps its existing scope.
[Source-boundary and layout tooling](../../../../docs/krs-typed-source-origins.md)

Set `STARSTREAM_NATIVE_AST_ORACLE` to the frozen native parser observer.
From `semantics/starstream-krs`:

```sh
leaf=syntax/kink/source-files/unicode-whitespace
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
