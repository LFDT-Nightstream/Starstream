# Nested record field match coverage

These fifteen authored source cases observe frozen Starstream checker diagnostics and KRS checked graph admission.
The native module-check observer is pinned in PROVENANCE.toml. The receipt records exact source hashes.
Each case feeds the same source bytes into the native compiler and the KRS checker.

| First distinguishing source | Frozen observation |
| --- | --- |
| record-matches | The canonical nested record covers the declaration's sole constructor. |
| record-alternate | A shape-equal foreign written name alone leaves E0027. |
| record-mixed | Canonical and foreign written names in the same record column leave E0027. |
| record-alternate-with-default | An enclosing wildcard covers the leftover part. |
| record-import-ascription-matches | The qualified provider name selects the field's declared origin. |
| record-import-ascription-alternate | Writing the import alias instead leaves E0027. |
| correlated-canonical-then-foreign-same-name-count | Distinct names in the true partition leave E0027 even when the false partition covers its canonical constructor. |
| correlated-mixed-with-local-default | A wildcard in the false partition supplies only that partition's default. |
| correlated-wildcard-before-canonical | A preceding local wildcard makes the matching canonical row redundant with E0028. |
| correlated-wildcard-before-foreign | The structurally valid foreign written constructor remains useful to the checker. |
| reordered-fields | Source field order does not move the Boolean coverage column. |
| reordered-after-wildcard | Constructor specialization retains the correlated Boolean sibling even when fields are reordered. |
| duplicate-nested-integer | Decimal and radix spellings of the same integer identify one value. |
| open-nested-integer | Finitely many literal integers leave E0027. |
| mixed-record-and-tuple | The same matrix can partition a structural Boolean tuple sibling. |

The runtime still selects fields by their typed structural projection.
A name occurring below a tuple or enum payload needs a separate source-type provenance handoff.
