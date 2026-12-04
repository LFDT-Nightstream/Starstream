# Postfix calls

Native Starstream parses a left fold of field and call suffixes over primaries, before prefix operators.
The syntax facet represents a call on a computed callee as `PostfixCall`, using the same `Arguments` grammar as named calls.
Named, scoped, and method calls keep their existing constructors and take priority when both productions describe the same surface form.
A further application to any of those results uses the general postfix constructor.

This corpus compares acceptance for 24 authored controls and the full normalized source AST for the 20 admitted controls.
The controls cover grouped names and fields, call and method results, literals, tuples, records, blocks, conditionals, matches, and mixed call/field chains.
The unary controls distinguish a prefix operator applied after a postfix chain from an explicitly grouped unary callee.
The malformed neighbors exercise missing, duplicated, and standalone separators and a missing closing parenthesis.

The native comparator uses the parser at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Its generic call projection retains both the native callee AST and the argument list.
The regression batch also compared all 18 language call cases and seven original upstream expression selectors with the same grammar.

Both AST patterns hit their selected grouped-call witnesses.
KINK killed both suffix mutations during reparsing. The lock reuses the grouped empty call and grouped qualified call as their first witnesses.
All four malformed suffixes rejected as expected.
Tier-one KINK coverage records five of 323 obligations for this source corpus. It observes the top-level parse and declaration rules, while the AST patterns and native comparisons examine the nested suffixes. [Coverage and lock digests](evidence.toml)

The comparisons cover source syntax.
The checker still needs to infer computed callee types and produce the native non-callable diagnostic for a value outside the function type.
Existing named and method-call checker paths continue to receive the same source constructors.

Run from `semantics/starstream-krs` with a native AST oracle built from the corresponding parser and projection.

```sh
"$KRS" kink emit --package starstream-syntax --definition parse --corpus syntax/kink/postfix-calls
"$KRS" kink compare --package starstream-syntax --definition parse \
  --corpus syntax/kink/postfix-calls --jobs 2 --locked
"$KRS" kink query --package starstream-syntax --definition parse \
  --corpus syntax/kink/postfix-calls --lock syntax/kink/postfix-calls/kink.lock --locked
"$KRS" kink run --package starstream-syntax --definition parse \
  --corpus syntax/kink/postfix-calls --jobs 2 --compile-workers 2 --locked
"$KRS" kink coverage --package starstream-syntax --definition parse \
  --corpus syntax/kink/postfix-calls --tier 1
```
