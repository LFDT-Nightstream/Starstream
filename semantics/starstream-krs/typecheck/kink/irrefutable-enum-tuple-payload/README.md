# Enum tuple payload bindings without a fallback

This comparison checks the same authored sources with KRS and the frozen Starstream module checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It observes ordered diagnostic codes, severities, and module identities.

Both named and positional payload patterns check the selected enum subject before nested product constraints.
Named and positional subject mismatches use E0008 and E0025 respectively.
The named subject mismatch also precedes a missing named field.
Wrong outer positional arity rejects the payload with E0024 before subject checking.
Malformed product shape is E0056.
A wrongly typed literal is E0008, including when a preceding well-typed radix literal is too large.
The compiler checks refutability before literal range and before the following body.
E0057 therefore takes precedence for a well-typed out-of-range pattern or a bad continuation after a refutable pattern.

A single-tag enum with a nested product of names, wildcards, and unit patterns admits an ordinary binding.
The [guest comparison](../../../interpret/kink/irrefutable-enum-tuple-payload/README.md) exercises both payload forms.
Source-ordered match arms with payload tests remain a separate scope.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen completion census module checker.
The adapter verifies its executable SHA-256.

```sh
leaf=typecheck/kink/irrefutable-enum-tuple-payload
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
"$KRS" kink emit --corpus "$leaf/hill-climb"
"$KRS" kink query --corpus "$leaf/hill-climb" --full --locked
"$KRS" kink run --corpus "$leaf/hill-climb" --jobs 2 --locked
"$KRS" kink coverage --corpus "$leaf/hill-climb" --tier 1 --locked
```

The direct checker corpus uses the same sources for scoped pattern, negative, and mutation evidence.
The three authored mutations test variant-tag coverage, payload literal refutability, and the order of subject checking and missing-field diagnostics.
The Tier 1 run covers seven selected binding and diagnostic rules and both outcomes of the outer positional arity guard.
The same run covers 604 of 4,519 Tier 1 obligations across the full emitted checker definition. [Scoped evidence](PROVENANCE.toml)
