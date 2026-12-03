# Prelude constructors with unresolved payloads

The exact original `Option::None`, `Result::Ok(42)`, and `Result::Err(false)` sources compare checker admission. The KINK patterns verify the active tag and payload and use a shared variable to check that the constructor and binding have the same checked type. An inactive payload whose type is unconstrained retains a type variable scoped to the checked body. The runtime still reads the active tag and fields.

Controls distinguish independent local type variables, nested prelude constructors, a call constraining a local value, and an incompatible active payload.

Native local bindings quantify free variables that are absent from the environment and have no integer constraint. For example, native admits `let a = Option::None; let x: Option<i64> = a; let y: Option<bool> = a;` in one function. KRS reports an assignment mismatch because references to the same local still share the original constraint. Scheme generalization and instantiation remain open.

The pinned checker also admits an expansive initializer and a mutable variable whose free payload type is instantiated separately at assignment and read. A probe assigns `Some(7)` and then reads the same local as `Option<bool>`. The pinned compiler refuses that program during code generation because its initializer still contains an unresolved type variable. The immutable dual-use probe reaches the same code-generation failure. Concrete annotations keep a single payload type, and the concrete controls reach component validation. The static acceptance rules and an executable mutable representation need separate decisions.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/open-prelude-values compare --locked --jobs 2
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/open-prelude-values query --locked
```
