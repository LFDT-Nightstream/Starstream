# Starstream typechecker

The standalone checker consumes source terms from `syntax/` and publishes shared `typed-ast/` terms.
The graph entry point checks dependency-ordered modules and preserves call targets and import bindings.
Grouped direct callees retain the same checked call targets as their ungrouped forms.
For a computed callee the checker collects its constraints and errors before classifying a known non-callable value. [Postfix call comparisons](kink/postfix-calls/README.md)
Named and aliased WIT functions carry their parameter and result types. A runtime call checks arity and argument types, then publishes the resolved host function and typed arguments. [Source handoff](../interpret/kink/runtime-arguments/README.md)
The host catalog can also supply a named structural record. The checker registers imported types before local aggregate declarations and retains the WIT identity in the typed import.
Record literals check field names and types. The checked fields follow declaration order, which is the native Wasm evaluation order. Constructor parameters and UTXO storage can carry the record shape.
The signer case checks a ledger public key stored by a constructor and read by a resource method before it resumes the continuation. [Ledger runtime cases](diagnostics-kink/ledger-runtime/FLOW.toml)
An import of a script from a separately selected contract has a coordinator target. A call to an embedded script has a local target with the same declaration identity.
Workspace selection is supplied by the source graph's entry list.
Local ABI effects carry the component-facing ABI and method names into the checked artifact. The checker resolves raised calls and ordered handler clauses, including scalar arguments and results. Captured outer bindings remain unpublishable while native Wasm lowering lacks handler captures.
Embedded tests carry their bodies and distinguish an absent description from an explicitly empty description. Both use the same native export annotation spelling.
The declaration registration pass checks aggregate names against the prelude and earlier aggregate declarations.
It checks repeated record fields and enum variants before the checker attempts to publish an artifact.
The checked artifact carries the name of each local aggregate declaration and its structural shape.
Fields and variants retain declaration order. Payloads distinguish unit, tuple, and record forms.
Literal let-else publishes a typed equality branch and requires the fallback to diverge.
The original guest tests compare both branches and narrow integer patterns against pinned Starstream. [Original pattern corpus](../interpret/kink/let-patterns/README.md)
Positional named-variant let-else checks the fallback before publishing the payload bindings and uses the existing checked variant match body. [Named-variant cases](kink/named-variant-let-else/README.md)
Token declarations require a mint function and exactly one `impl Token` block. These structural checks precede the prohibition on explicit mint result types. [Token diagnostic comparisons](diagnostics-kink/parity/FLOW.toml)
The checker publishes token storage with its field types and indexed flags. Mint, burn, attach and detach members retain their checked bodies. A mint call returns the concrete token type even though the mint body itself returns unit. [Token declaration comparisons](diagnostics-kink/token-runtime/FLOW.toml)
An argument with the built-in `Token` ABI can use `attach` and `detach`. The checked call carries the token operation. Their holder must already be a `Utxo`, since they borrow it. Passing a concrete UTXO to another parameter typed `Utxo` records an explicit upcast in the checked expression.
Inside an `impl Token` hook, the holder is borrowed: it may only be a method receiver, an `is` operand or the holder of `attach` or `detach`, also once narrowed. A `mint fn` may not take its own token type.
The built-in `TokenReleased` import retains its WIT identity and requires `raise`, including through an alias. [Token ABI and effect diagnostics](diagnostics-kink/token-runtime/FLOW.toml)

## Evidence

| Evidence | Observations |
| --- | --- |
| [Checked artifact](kink/FLOW.toml) | Independent KRS and native agreement on type widths, lexical slots, resolved references, and supported scalar, resource, and aggregate declarations |
| [Checked graph handoff](kink/handoffs/FLOW.toml) | Declared contract entries, imported call roles and signatures, nested typed expressions, and argument rejection |
| [Diagnostic family pairs](diagnostics-kink/parity/README.md) | Independent KRS and native rejection families on the same fixtures |
| [Native diagnostic snapshots](diagnostics-kink/FLOW.toml) | The compiler's diagnostic text, labels, help, source attribution, and order |
| [Native checker tests](kink/upstream/FLOW.toml) | Pinned native inference, warnings, and diagnostics from compiler tests |

The [diagnostic inventory](../docs/compiler-diagnostic-inventory.toml) supplies the denominator and exact native source fixtures.
The diagnostic family report counts cases with both checkers agreeing. Native snapshots and cases where one checker failed to answer have separate dispositions.
Source origins are currently unlocated in the checked artifact. The native snapshots preserve their compiler's rendered locations. [KRS source origin request](../docs/krs-typed-source-origins.md)

## Static work still open

- Check first-class callable values and retain the callee computation in the checked artifact. Match the native diagnosis of a callee with an unresolved inferred type. [Postfix call comparisons](kink/postfix-calls/README.md)
- Extend checked aggregate terms for refutable tuple patterns in match arms, record and nested payload bindings, generic enum constructors, and aggregate result types. A refutable named binding without `else` still needs the source form that reaches native E0057. [Native type inference cases](../../../starstream-compiler/src/typecheck/tests.rs)
- Model ownership, borrows, capability narrowing, imported effects, and handler captures. Constructor and public-local disclosure checks cover only the currently modeled forms. Use the native [inference rules](../../../starstream-compiler/src/typecheck/infer.rs) and the [resource and ABI specification](../../../docs/language-spec.md#public-utxo-methods) to scope additional witnesses.
- Check token signature registration, member bodies, storage, and ABI conformance. Native registration can report `E0011` for an unknown mint result type before checking declaration shape. An invalid preceding ABI implementation can report `E0048` before the checker reaches an annotated mint. Tokens that pass the structural checks still require a checked artifact representation.
- Extend name resolution to namespace imports, imported Wasm and WIT shapes beyond the supplied signatures, and ambiguous or invalid visibility. The native [module loader](../../../starstream-compiler/src/module_graph.rs) and [upstream workspace corpus](diagnostics-kink/upstream/FLOW.toml) supply source cases.
- Compare primary diagnostic locations, related labels, multi-error ordering, and warnings after typed source origins are available. Preserve native-only evidence for those separate obligations in the [compiler diagnostic inventory](../docs/compiler-diagnostic-inventory.toml).
