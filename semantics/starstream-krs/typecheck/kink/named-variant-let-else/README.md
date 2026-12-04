# Named tuple variant let-else

The checker checks the initializer in the enclosing scope and the fallback in a child scope before binding the pattern.
The success path binds payload positions in the containing block and checks that block's remaining return obligations.
A positional variant binding against a closed Option, Result, or declared enum uses the existing checked `MatchVariants` body.
A Boolean or integer pattern continues to use the scalar let-else rule.

The corpus includes the original compiler fixtures `let_else_pattern`, `let_else_must_diverge`, and `let_else_return_does_not_cover_success_path`.
The comparison checks acceptance and diagnostic families.
All 19 original and control rows passed a fresh-cache locked replay at the completion target.
The three original source bodies match the frozen native test literals byte for byte after applying the native fixture indentation wrapper. [Completion receipt](completion-target.toml)
Additional controls cover Ok and Err payloads, Option and declared enum payloads, same-block duplicates, and parent-scope shadowing.
They distinguish an initializer name error, a fallback name or fallthrough error, a payload arity error, and a scrutinee type error.

These checks accept typed Result arguments.
Generic constructor inference and empty, record and nested payload patterns have separate dependencies.
The exact `refutable_let_pattern_requires_else` source is covered in the ordinary positional binding corpus. [Variant binding corpus](../variant-binding/README.md)

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.
Point `STARSTREAM_MODULE_CHECK_ORACLE` at the single-file observer for the desired native pin.

```sh
bun progress.ts run typecheck typecheck/kink/named-variant-let-else compare --locked
```

The separate scratch runtime probe made the accepted original function a script export so the guest could receive tagged input directly.
The Ok input with payload 42 returned 42, while the Err input with payload 74 returned the fallback 0.
The workspace native observer obtained the same two values from an embedded test appended to the original function.
These observations use different invocation wrappers and are independent of the locked static comparison.
