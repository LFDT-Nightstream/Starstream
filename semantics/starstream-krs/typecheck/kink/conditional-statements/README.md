# Continued conditional statements

The parser retains an explicit semicolon on a continued conditional.
The checker applies the conditional statement rules and preserves the enclosing callable's return destination for each arm.
Branch result constraints still apply, including the unit requirement for a conditional without `else`.

Eleven authored controls compare admission and diagnostic categories with Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The [guest corpus](../../../interpret/kink/conditional-statements/README.md) compares the early return and the path that reaches the continuation on the same source.
