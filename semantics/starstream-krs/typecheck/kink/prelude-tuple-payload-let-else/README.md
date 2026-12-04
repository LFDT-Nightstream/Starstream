# Tuple payload let-else patterns for Option and Result

This comparison uses the same authored source with KRS and the frozen Starstream module checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It observes ordered diagnostic codes, severities, and module identities.

The initializer annotation and fallback are checked before the constructor pattern.
Constructor arity is checked before its enum type.
The selected case's payload shape is checked before its child patterns, and children are checked in source order.
The negative fixtures cover E0003 (initializer annotation), E0058 (fallback divergence), E0024 (constructor arity), E0025 (subject type), E0056 (tuple shape), E0008 (literal type), E0044 (literal range), and E0001 (pattern-only name in fallback).
The plain-binder Option and Result control covers the existing path.

The [guest comparison](../../../interpret/kink/prelude-tuple-payload-let-else/README.md) uses concrete payload representations.
Unconstrained pattern binding schemes and native lowering have a [separate boundary](known-boundaries/README.md).

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the completion census module checker.
The adapter verifies its executable SHA-256.

```sh
"$KRS" kink compare --corpus typecheck/kink/prelude-tuple-payload-let-else --jobs 1 --locked
```
