# Public tuple bindings and scalar formals

This comparison typechecks the same source bytes with native Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and the KRS checker.
The native and KRS peers compare ordered warning and error families through the single-file and module-graph entry points.
The KRS observation also checks each warning's owning constructor or public method.

The public tuple forms reuse the ordinary irrefutable tuple binder.
The checker requires a public initializer before binding any element. A private element still requires disclosure when the pattern discards it.
Each named projection receives the declaration's visibility and mutability. Explicit disclosure can make a private initializer public.
Ordinary tuple binders stay private, including mutable binders initialized from public inputs.

| Control | Checker observation |
| --- | --- |
| Fully public scalar `&&`, `\|\|`, `!` and `!=` from public formals, and explicit disclosure of a private operand | One W0001 at the relevant public expression's disclosure. |
| Private scalar operand in a written storage expression | E0045. |
| Public tuple, nested tuple and disclosed initializer | W0001 on each redundant disclosure of a projected public scalar. |
| Private tuple initializer, including a discarded private element | E0045. |
| Mutable public tuple updated from a public expression | Admitted with W0001 on the projected scalar disclosure. |
| Mutable public tuple later assigned a private value | W0001 before E0045. |
| Ordinary immutable and mutable tuple binders | Admitted with no redundant-disclosure warning. |
| Terminal public and mutable-public tuple forms | Admitted. |
| Local shadow of a public formal | Only the original public formal read warns. |

The unchanged original `disclose_private_value_does_not_warn` and `required_storage_disclose_does_not_warn` selectors compare zero warning reports.
The ordered warning and error families, checker body owners and lexical qualifier behavior are available through the typed checker. Exact diagnostic labels, positions, and help text require source provenance.

The source AST has four public tuple declaration constructors. The native AST projection compares their qualifiers with the same source inputs. [Public tuple source AST](../../../../../../../syntax/kink/public-tuple-bindings/README.md)
The source graph carries those parsed terms, and checked publication uses the same tuple, local slot and projection vocabulary.
Annotated tuple declarations and public refutable patterns have separate source and checker obligations.

From `semantics/starstream-krs` with the configured KRS and pinned native oracle:

```sh
leaf=typecheck/kink/upstream/diagnostics/public-disclosure-order/formal-parameters/tuple-bindings
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```
