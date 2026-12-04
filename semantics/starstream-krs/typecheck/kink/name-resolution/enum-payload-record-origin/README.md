# Record constructor names inside enum payloads

The first eight authored sources compare the frozen Starstream module checker with the checked KRS graph.
The [native receipt](NATIVE-RECEIPT.json) binds all source digests and the frozen executable digest at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

Named and positional enum payloads each exercise the same four cases.
The declared `Inner` rows cover their Boolean partition.
Using only structurally equal `Other` rows leaves an incomplete match.
Mixing `Inner` with `Other` still leaves the declared constructor incomplete.
A wildcard default makes the `Other` form exhaustive.
The native checker admits the canonical and wildcard-default cases and reports E0027 for the other four.

The recorded baseline reports `return-mismatch` for all eight cases before the checker produces an executable graph.
The expanded corpus has 59 sources covering projection, diagnostic order, scrutinee ownership, row correlations, and tuple, unit, nested enum, Option, and Result siblings.
The two integer additions test direct payload literals and literals under nested tuple positions.
The child-layout case tests a projected record with both record and tuple fields.
Four extra Option cases cover nested custom enum tags, missing coverage and redundant rows.
The [nested Option leaf](nested-option/FLOW.toml) checks guards inside projected record fields.
The peer relation compares ordered diagnostic module, kind and code against the frozen checker.
The [guest corpus](../../../../interpret/kink/enum-payload-record-matches/README.md) separately checks event order and values.

The checker preserves the enum payload's ordered declaration TypeRefs independently of the structural enum layout.
It uses the resolved nested record constructor for structural field binding while retaining its written name for coverage.
The matrix specializes the same row by the outer tag and by the inner declared record constructor so guards and wildcard defaults apply to the correct payload fields.
The executable projection still operates on the selected tag and structural field positions.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker and run from `semantics/starstream-krs`.

```sh
leaf=typecheck/kink/name-resolution/enum-payload-record-origin
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --output json
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
