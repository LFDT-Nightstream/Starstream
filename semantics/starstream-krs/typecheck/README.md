# Starstream typechecker

The standalone checker consumes source terms from `syntax/` and publishes shared `typed-ast/` terms.
The graph entry point checks dependency-ordered modules and preserves call targets and import bindings.
Grouped direct callees retain the same checked call targets as their ungrouped forms.
For a computed callee the checker collects its constraints and errors before classifying a known non-callable value.
Named and aliased WIT functions carry their parameter and result types. A runtime call checks arity and argument types, then publishes the resolved host function and typed arguments. [Interpreter corpus](../interpret/kink/FLOW.toml)
The host catalog can also supply a named structural record. The checker registers imported types before local aggregate declarations and retains the WIT identity in the typed import.
Record literals check field names and types. The checked fields follow declaration order, which is the native Wasm evaluation order. Constructor parameters and UTXO storage can carry the record shape.
The signer case checks a ledger public key stored by a constructor and read by a resource method before it resumes the continuation.
An import of a script from a separately selected contract has a coordinator target. A call to an embedded script has a local target with the same declaration identity.
Workspace selection is supplied by the source graph's entry list.
Local ABI effects carry the component-facing ABI and method names into the checked artifact. The checker resolves raised calls and ordered handler clauses, including scalar arguments and results. A handler may read its parameters, bindings declared in its own body and the current resource's storage.
References to enclosing activation arguments and locals are rejected with `handler-capture`.
The checker preserves more specific declaration or assignment errors discovered before capture validation.
Embedded tests carry their bodies and distinguish an absent description from an explicitly empty description. Both use the same native export annotation spelling.
The declaration registration pass checks aggregate names against the prelude and earlier aggregate declarations.
It checks repeated record fields and enum variants before the checker attempts to publish an artifact.
The checked artifact carries the name of each local aggregate declaration and its structural shape.
Fields and variants retain declaration order. Payloads distinguish unit, tuple, and record forms.
Literal let-else publishes a typed equality branch and requires the fallback to diverge.
Positional named-variant let-else checks the fallback before publishing the payload bindings and uses the existing checked variant match body.
Token declarations require a mint function and exactly one `impl Token` block. These structural checks precede the prohibition on explicit mint result types.
The checker checks callback bodies in source order across the whole `impl Token` block, then checks the collected signatures against the ABI. Warnings from earlier callbacks survive a later body or conformance error.
The checker publishes token storage with its field types and indexed flags. Mint, burn, attach and detach members retain their checked bodies. A mint call returns the concrete token type even though the mint body itself returns unit.
An argument with the built-in `Token` ABI can use `attach` and `detach`. The checked call carries the token operation. Passing a concrete UTXO to a parameter typed `Utxo` records an explicit upcast in the checked expression.
The built-in `TokenReleased` import retains its WIT identity and requires `raise`, including through an alias.

## Evidence

| Evidence | Observations |
| --- | --- |
| [Single-file typechecker corpus](kink/FLOW.toml) | `starstream-typecheck:main` ([patterns](kink/PATTERNS.toml) · [mutations](kink/MUTATIONS.toml) · [lock](kink/kink.lock)): type widths, lexical slots, resolved references, scalar/resource/aggregate/token declarations, and cross-checks against the native compiler |
| [Module-graph typechecker corpus](kink/graph/FLOW.toml) | `starstream-typecheck:graph` ([patterns](kink/graph/PATTERNS.toml) · [mutations](kink/graph/MUTATIONS.toml) · [lock](kink/graph/kink.lock)): declared contract entries, imported call roles and signatures, nested typed expressions, warnings, and argument rejection |

Source origins are currently unlocated in the checked artifact.

## Static work still open

- Check first-class callable values and retain the callee computation in the checked artifact. Match the native diagnosis of a callee with an unresolved inferred type.
- Extend checked aggregate terms for refutable tuple patterns in match arms, record and nested payload bindings, generic enum constructors, and aggregate result types. A refutable named binding without `else` still needs the source form that reaches native E0057. [Native type inference cases](../../../starstream-compiler/src/typecheck/tests.rs)
- Model ownership, borrows, capability narrowing, and imported effects. Constructor and public-local disclosure checks cover only the currently modeled forms. Use the native [inference rules](../../../starstream-compiler/src/typecheck/infer.rs) and the [resource and ABI specification](../../../docs/language-spec.md#public-utxo-methods) to scope additional witnesses.
- Check token signature registration, member bodies, storage, and ABI conformance. Native registration can report `E0011` for an unknown mint result type before checking declaration shape. An invalid preceding ABI implementation can report `E0048` before the checker reaches an annotated mint.
- Extend name resolution to namespace imports, imported Wasm and WIT shapes beyond the supplied signatures, and ambiguous or invalid visibility. The native [module loader](../../../starstream-compiler/src/module_graph.rs) supplies reference cases.
- Compare primary diagnostic locations, related labels, multi-error ordering, and warnings once typed source origins are wired end-to-end.
