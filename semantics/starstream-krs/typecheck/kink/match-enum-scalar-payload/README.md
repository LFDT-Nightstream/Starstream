# Direct scalar fields in fixed enum match patterns

The same authored source runs through KRS and the frozen Starstream checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The projection compares ordered diagnostic codes, severities, and module identities.

Both named and positional fields can constrain a Boolean or integer directly.
A Boolean field has two values, so matching true and false exhausts that field under the selected tag.
Integer literal rows leave an open remainder, and decimal and radix spellings compare by value.
The controls check a useful wildcard after a narrower row, redundant rows, missing coverage, and the precedence of type and range diagnostics.
The [guest comparison](../../../interpret/kink/match-enum-scalar-payload/README.md) exercises selected arms and scrutinee effects.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen completion census module checker.
The adapter verifies its executable SHA-256.

```sh
"$KRS" kink compare --corpus typecheck/kink/match-enum-scalar-payload --jobs 1 --locked
```

The checker-only [hill-climb corpus](hill-climb/FLOW.toml) reuses the same sources.
Its claims distinguish an open integer domain from an out-of-range literal in a covered match.
Its mutations remove one direct field discriminant at a time or disable direct scalar patterns in fixed enum matches.

```sh
corpus=typecheck/kink/match-enum-scalar-payload/hill-climb
"$KRS" kink emit --package starstream-typecheck --definition main --corpus "$corpus"
"$KRS" kink query --package starstream-typecheck --definition main --corpus "$corpus" --locked
"$KRS" kink run --package starstream-typecheck --definition main --corpus "$corpus" --locked
```
