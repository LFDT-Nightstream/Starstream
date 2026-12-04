# Unit fields in fixed enum match patterns

KRS and the frozen Starstream checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a` check the same authored sources.
The projection compares ordered diagnostic codes, severities, and module identities.

The `()` pattern checks the selected payload field's type.
It covers unit's single value and introduces no binding.
A unit field and a wildcard cover the same values, so the second of two otherwise identical rows is redundant.
Other enum tags still need coverage.
The positional controls also check that a mismatched enum subject is diagnosed before its incorrect payload type.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen completion census module checker.
The adapter verifies its executable SHA-256.

```sh
"$KRS" kink compare --corpus typecheck/kink/match-enum-unit-payload --jobs 1 --locked
```

The [guest comparison](../../../interpret/kink/match-enum-unit-payload/README.md) checks the unit field alongside a Boolean test and an ordinary bound field.
