# Bitwise syntax hill-climb

The corpus uses the original precedence, compact generic and discarded-shift sources.
Two additional programs distinguish left associativity and precedence over ordering.
Four malformed programs exercise separated angle tokens, a missing shift count and a missing generic closer.
The six supplemental programs compare parser admission against frozen native Starstream.
The two supplemental positive programs also compare normalized ASTs.

The patterns witness the five grammar shapes.
The mutations challenge precedence, associativity and the spelling of right shift.
KINK's tier-one syntax tree coverage counts constructors inspected or built during the rewrite.
The parse facet binds the AST as part of the initial configuration, so the bitwise constructors nested in that input remain open in that counter.
The pattern, native AST and grammar mutant results record their behavior at the parser boundary.

Run from the KRS workspace with the same frozen `STARSTREAM_NATIVE_AST_ORACLE` as the [original corpus](../README.md).

```sh
leaf=syntax/kink/bitwise-upstream/hill-climb
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink coverage --corpus "$leaf" --tier 1 --output json
"$KRS" kink run --corpus "$leaf" --locked --compile-workers 2 --jobs 2
```
