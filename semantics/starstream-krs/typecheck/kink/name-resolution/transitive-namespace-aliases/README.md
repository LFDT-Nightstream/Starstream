# Namespace aliases across path imports

Path imports bind aliases in the importing module's lexical scope.
A caller can invoke a bridge's declared wrapper, and it can independently import the bridge's dependency.
The bridge publishes its declared wrapper while keeping the alias it used inside the wrapper local.

The fixtures adapt [the original path non-re-export workspace](../../../../../../starstream-compiler/src/typecheck/tests.rs#L2905).
They reuse its exact leaf file, replace the middle file's named import with `Hidden`, and vary the entry file.
The [native receipt](PROVENANCE.toml) records the exact file digests and ordered diagnostics from Starstream `583a8b25`.

| Entry | Frozen native observation |
| --- | --- |
| `direct-and-bridge-local` | Both the caller's direct `Leaf::leaf()` and the bridge's wrapper are admitted. |
| `qualified-transitive-alias` | `Mid::Hidden::leaf()` yields `UnknownNamespace(Hidden)` in `main.star`. |
| `named-transitive-alias` | `import { Hidden } from "./mid.star"` yields `UnknownImportName(Hidden)` in `main.star`. |
| `unqualified-transitive-alias` | `Hidden::leaf()` without a caller import yields `UnknownNamespace(Hidden)` in `main.star`. |
| `same-alias-own-scope` | The caller and bridge independently bind the same alias and both calls are admitted. |
| `same-local-alias-twice` | Two imports named `Mid` in `main.star` yield `NamespaceAlreadyDefined(Mid)`. |

The [checked graph witness](binding-witness.ts) exercises the admitted same-alias case.
It requires one canonical `leaf.star` node, two independent lexical `Hidden::leaf` bindings to its typed declaration, and a separate `Mid::mid` binding to the bridge's declaration.
The [source loader corpus](../../../../syntax/kink/module-graph-upstream/completion-target/README.md) owns reachability and cycle diagnostics.

Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_NATIVE_ORACLE` set to the configured executable and frozen module-recovery observer.

```sh
leaf=typecheck/kink/name-resolution/transitive-namespace-aliases
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked --cache "$(mktemp -d)"
bun "$leaf/binding-witness.ts"
```
