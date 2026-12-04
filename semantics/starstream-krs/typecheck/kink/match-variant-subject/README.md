# Match subject diagnostics for enum variants

The same authored sources are checked through the KRS module graph and the frozen Starstream module checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The projection compares the ordered diagnostic module, code, and severity.

| Boundary | Frozen code |
| --- | --- |
| Named variant with the wrong scalar or enum scrutinee | E0008 |
| Positional or bare unit variant with the wrong scrutinee | E0025 |
| Wrong positional arity together with the wrong scrutinee | E0024 |
| Named variant with the wrong scrutinee and a bad payload pattern | E0008 |
| Unknown label for a valid named scrutinee | E0018 |
| Missing label for a valid named scrutinee | E0020 |
| Repeated binder for a valid scrutinee | E0002 |
| Unknown named variant | E0016 before scrutinee unification |

The non-unit named and positional source pairs isolate the spelling of the variant from the type of the scrutinee.
Nested controls compare a named child and a positional child with the wrong type and verify that the outer positional check runs first.
Correct named and positional subjects exercise the ordinary accepted path.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the completion census module checker.
The adapter verifies the executable's SHA-256 and the exact source bytes before running its module-check mode.

```sh
"$KRS" kink emit --package starstream-diagnostic-input --definition main \
  --corpus typecheck/kink/match-variant-subject
"$KRS" kink compare --corpus typecheck/kink/match-variant-subject --jobs 1 --locked
```

The native receipt records the digest and ordered native codes of each fixture.
Its independent replay uses the same frozen mode.

```sh
bun typecheck/kink/match-variant-subject/verify-native.ts
```

Nested constructor lookup precedes the child scrutinee check after the enclosing pattern has admitted the scrutinee.
A valid positional constructor also checks its declared arity before unifying the child subject.
Wrong constructor forms use the native lookup family for the source spelling.
A bare positional constructor is a known function constant and receives the enum-pattern mismatch diagnostic.
The accepted nested controls use matching named and positional constructor forms.

The two outermost wrong-form controls exercise the same diagnostic mapping.
The positional spelling of a named constructor reports E0001.
The bare spelling of a positional constructor resolves a function constant and reports E0025.
