# Enum pattern names at module scope

Eight authored fixtures compare ordered module diagnostics with the frozen compiler.
The KRS peer requires a published checked graph for admission.

| Source | Frozen behavior |
| --- | --- |
| bare-local-binding | A bare name matching a variant spelling binds even when the scrutinee has the enum's type. An ordinary let at the same spelling also binds. |
| bare-local-value | A variant spelling without its enum namespace is an unbound value, E0001. |
| qualified-local-constant | Each of two qualified unit constructors covers one tag. |
| qualified-local-incomplete | One qualified constructor leaves the other tag uncovered, E0027. |
| bare-imported-constant | A direct named import cannot find the variant in the provider's root exports, E0037. |
| named-imported-enum | Importing the enum under another name keeps its members qualified. The bare variant spelling still binds. |
| namespace-imported-enum | A file namespace keeps the enum and member qualifications. |
| bare-prelude-binding | Bare None is an ordinary binding. The prelude registers the unit constant in the Option namespace. |

The frozen parser accepts simple identifiers for named imports.
A qualified variant path cannot be written in the named import list.
The compiler imports the enum namespace as one member and does not copy its constants into the surrounding namespace.
No source-legal route to a root enum constant was found at this pin. The source cases exercise the reachable rules.

From the semantics/starstream-krs directory, supply the frozen executable as STARSTREAM_MODULE_CHECK_ORACLE.

```sh
leaf=typecheck/kink/name-resolution/enum-pattern-name-scope
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
