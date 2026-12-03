# Result and named-pattern binding dependency check

The eight original compiler selectors in `starstream-compiler/src/typecheck/tests.rs` pass their snapshots at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Pinned native Starstream parses all eight.
The five positive sources check, while the remaining sources report E0058 for a fallthrough fallback, E0010 for a missing success-path return, and E0057 for a refutable binding without an else block.

| Stage | Evidence | Remaining dependency |
| --- | --- | --- |
| Source AST | All eight exact cases parse in KRS. The ordinary `let Result::Ok(value) = result;` now uses the shared structured binding production. | Mutable and annotated named binding forms have separate grammar obligations. [Source AST corpus](../../../syntax/kink/variant-binding/README.md) |
| Closed type annotations | The checker registers `Result`, resolves its two arguments through the shared Option/Result argument mapper, and publishes the ordered enum shape for parameters and function returns. | Component transport of enum arguments and results has its own comparison boundary. [Original enum fixture](../../../interpret/kink/option-result/README.md) |
| Construction | Closed Option and Result constructors share the prelude enum scheme with pattern checking. Constructor arguments and the enclosing type constrain fresh payload variables. Three exact compiler cases and eight controls have a checker comparison. | Generic use across several local references requires type schemes. [Constructor diagnostics](../upstream/diagnostics/prelude-constructors/README.md) |
| Open typed values | The checked artifact for `Ok(42)` keeps a free Err payload variable. The artifact for `Err(false)` keeps a free Ok payload variable. Both arguments are closed for the annotated case. | KRS retains local variable identities and still needs scheme generalization for polymorphic lookup. [Open constructor corpus](../upstream/diagnostics/open-prelude-values/README.md) |
| Variant `let … else` | All three original positional `let … else` cases have direct checker evidence. The fallback is checked outside the payload binding scope. The success continuation retains the enclosing return expectation. | Empty, record and nested payload patterns remain open. [Named tuple variant corpus](../named-variant-let-else/README.md) |
| Ordinary positional variant binding | The original named binding without a fallback reports E0057. A single-variant enum with identifier and wildcard payloads binds successfully. | Literal and nested payload patterns need structural exhaustiveness. [Variant binding corpus](../variant-binding/README.md) |
| Match in a value context | The original `result_pattern_matching` binds a match result rather than returning it directly. A corresponding user-declared enum control isolates that gap from Result constructor lookup. | Publish a value-producing match using the existing checked arm representation. The interpreter's match-arm tail needs an expression result destination distinct from an explicit return to the enclosing function. |

An initial shared inference design can generalize the current `Expected::Option` path to a prelude enum application with a declaration and a list of type references.
The resolver can instantiate a scheme at every constructor or pattern site, unify equal applications argument by argument, and ground a closed scheme to the same checked enum type used today.
The current planned variant constructor stores a ground type. It would carry an inference reference until checked artifact publication so that context can constrain either Result payload.
Use native variant ordering `None`, `Some` and `Ok`, `Err`.
The native enums compare structurally, including variant order and payload shape.

For supported positional `let … else` patterns, the checked body uses `MatchVariants` with the success continuation as the bound arm and the fallback for the remaining cases.
The existing interpreter evaluates the subject once and binds payload slots immediately before the selected arm.
The ordinary positional binding path checks irrefutability before the success continuation.

The existing named-variant execution fixture returns 42 and 0 with the canonical interpreter.
A scratch probe used a separately declared enum with the same structural layout as the checked Result argument.
Pinned native checking accepts the source below.

```starstream
enum ResultView { Ok(i64), Err(bool) }

script fn inspect(x: Result<i64, bool>) -> i64 {
    match x {
        ResultView::Ok(value) => { value },
        ResultView::Err(_) => { 0 },
    }
}
```

The KRS typed invocation `inspect` returns 42 for `{ Variant: { index: 0, fields: [42] } }` and 0 for `{ Variant: { index: 1, fields: [false] } }`.
It refuses `{ Variant: { index: 0, fields: [false] } }` with `invalid-export-arguments`.
The probe exercises the closed artifact and runtime boundary while prelude constructor and pattern lookup remain open.

The annotation patch changes checker rules only.
Option and Result now resolve source argument types through the same ordered fold.
When an Option annotation has both an unknown argument and incorrect arity, the checker reports the argument error first, as the pinned native checker does.
Closed Option annotations and its existing parameter pattern remain valid.
Pinned native checks of bare `Option` and `Result` in value positions both report E0001.
The candidate models both as type bindings and gives both the same value-position rejection.
The annotated `Result::Ok` and the annotated `Option::Some` now publish ground checked values, and `Option::Some(42)` infers its payload.
The exact unannotated `Result::Ok`, `Result::Err`, and `Option::None` leave the inactive payload as a body-scoped type variable.
The result-valued match remains a separate lowering obligation.
