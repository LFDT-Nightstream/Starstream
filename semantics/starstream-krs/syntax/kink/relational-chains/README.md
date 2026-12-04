# Relational operator chains

The frozen parser handles `<`, `<=`, `>`, and `>=` in a single left-associative pass.
The normalized AST comparison checks two mixed chains and explicit grouping on each side.
For example, `a < b <= c > d >= e` has `GreaterEqual` at its root, with `GreaterThan`, `LessEqual`, and `LessThan` nested down the left.
The adjacent precedence controls cover compact shifts, bitwise and logical expressions, unary negation, and field and call postfixes.
The malformed controls vary a missing right operand, consecutive operators, a third shift marker, and an incomplete grouped comparison.

The acceptance view covers all inputs and the AST view covers every accepted input.
Identifiers are parse-only operands.
The paired observations make no claim about semantic operand types or diagnostic text equality.

[Provenance](PROVENANCE.toml) binds the sources to the frozen observer and records the native rejection messages.
Use an attested native binary prepared by the [completion-target link recipe](../upstream/completion-target/link-native.ts).

From `semantics/starstream-krs`, using the workspace's pinned KRS binary:

```sh
leaf=syntax/kink/relational-chains
export STARSTREAM_TARGET_PARSER_ORACLE=/path/to/frozen/parser/observer
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --baselines-only
```
