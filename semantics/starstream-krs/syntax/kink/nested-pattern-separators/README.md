# Nested pattern separator boundaries

The exact match inputs vary where a delimiter belongs within an ordinary tuple, a named tuple constructor, or a named record pattern.
The accepted cases include trailing commas at successive levels, qualified constructor paths, unit, empty named tuples, empty record patterns, and a tuple inside a named variant field.
The malformed controls check a singleton anonymous tuple, missing child or separator, doubled separators, and a separator before the first child of an otherwise empty pattern.

The required acceptance view compares the frozen native parser and current KRS parser on all fixtures.
The required AST view compares their normalized source structure on accepted inputs.
The source declarations serve as parser inputs.
The corpus measures neither type-checking admission nor guest behavior.

The [provenance](PROVENANCE.toml) binds each exact source and the frozen native observer.
Use the native observer prepared by the [completion-target link recipe](../upstream/completion-target/link-native.ts) with matching attestation.

From `semantics/starstream-krs`:

```sh
leaf=syntax/kink/nested-pattern-separators
export STARSTREAM_TARGET_PARSER_ORACLE=/path/to/frozen/parser/observer
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
"$KRS" kink query --corpus "$leaf" --locked
```
