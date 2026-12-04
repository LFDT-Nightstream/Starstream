# Integer literal tests in tuple let-else

The authored cases compare the checker with native Starstream at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
They cover decimal and radix literals, a narrow unsigned field, and a nested product whose integer and Boolean tests can fail independently.
The negative cases exercise literal type and range, fallback ordering, and the exhaustiveness requirement on plain let.

The typed-artifact patterns check that decimal and radix forms emit the same integer test, a narrow unsigned field determines the literal type, and a nested product retains both tests in source order.
Diagnostic patterns record each rejection reason.
Three mutations challenge literal range checking, the second field test, and fallback diagnostic precedence.
The [guest corpus](../../../interpret/kink/integer-tuple-let-else/README.md) executes the four admitted source fixtures.

Run from `semantics/starstream-krs` with the [frozen module checker](../boolean-tuple-let-else/README.md).

```sh
leaf=typecheck/kink/integer-tuple-let-else
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --jobs 2 --compile-workers 1 --locked
```
