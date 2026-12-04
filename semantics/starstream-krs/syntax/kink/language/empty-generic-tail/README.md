# Empty generic arguments at a paired close

The native parser admits an empty generic argument list at any type depth.
KRS groups adjacent closing angle brackets in pairs, using the same `>>` token as right shift.
The empty-tail case reuses that token and gives the open generic list its missing empty alternative.

The original `annotation-empty-generic-arguments` and `annotation-spaced-empty-generics` programs share their byte-identical fixtures with the parent language corpus.
The added controls cover the smallest empty inner list, a qualified inner head, two pairs of closing brackets, mixed single closers, a nonempty neighboring list and ordinary right shift.
Missing and extra closing brackets and a comma without an argument remain parse rejections.

The native AST peer compares every admitted declaration.
In particular, `A<B<>>` retains the outer type `A` with one inner argument whose type head is `B` and whose argument list is empty.
The same comparison retains the nesting in the four-level case.
The AST adapter preserves the empty-tail packing when two closes share a token.

[Exact source and preflight identities](PROVENANCE.toml)

Use the frozen native observer at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` with the current syntax AST projector.
The existing [completion-target linker](../../upstream/completion-target/link-native.ts) can use the pinned native libraries.
Set `STARSTREAM_NATIVE_AST_ORACLE` to the linked executable and run from `semantics/starstream-krs`.

```sh
leaf=syntax/kink/language/empty-generic-tail
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
