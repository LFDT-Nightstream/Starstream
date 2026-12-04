# Integer right edges of binary expressions

The original `effect_raise_params.star`, `integer_radix.star`, and `multiple_functions.star` fixtures compare exact binary expression ranges at Starstream `583a8b2511f3ada84e9d10e297b357e8bbc468a`.
Each observer selects binary expressions in named top-level bodies whose rightmost contained atom is an integer.
The peer assertion compares the body name, binary operator, original range, and integer occurrence range.
The selection uses the same observer's typed atom and compound ranges and includes the asserted ranges verbatim.

The native parser's binary span combines its operand ranges.
An integer expression's native range ends at the literal, including within a left-associated chain or a tail expression.
The five selected binary expressions include the previous full chain in `integer_radix.star`.
They add two nested left subexpressions in that chain and one tail expression apiece in `effect_raise_params.star` and `multiple_functions.star`.
The adjacent comparator continues to cover binary ranges whose rightmost atoms include names.
The [compound census](../AUDIT.toml) retains its 38 trailing-padding differences and the distinct method-head and yield wrappers.

Set the frozen native expression observer, KRS located parser, and parser IR as for the [compound comparison](../README.md).

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/compound/literal-right-edge
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
