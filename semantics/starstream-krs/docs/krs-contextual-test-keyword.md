# Contextual `test` in KRS source parsing

Starstream accepts `test` as a function name and also uses it to introduce test declarations.
KRS's scanner selects the literal `test` token in both positions.
The Starstream KRS grammar expects an identifier after `script fn`, so KINK refuses the program before execution.
The concrete Starstream parser and typechecker accept the source.

With the Starstream KRS definition selected, parse this source as `Program`.

```starstream
script fn test(x: i64, y: i64) -> i64 {
    x + y
}
```

KINK reports `unexpected token 'test' following token 'fn'` and explains that the literal token took precedence over the identifier regex.
This affected five checked addition invocations from the upstream overflow tests.
The differential fixtures currently use `check_add` for that export and preserve the upstream body, inputs, and assertions.

A shared literal token that the grammar can also admit as an identifier would let both source positions use the same scanner token.
A regression should parse both a `script fn test` and a `test "example"` declaration in a single program and preserve the name `test` at the script entry point.
