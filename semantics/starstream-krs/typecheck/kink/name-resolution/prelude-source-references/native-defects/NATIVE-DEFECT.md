# Prelude constructor type variables leak across native patterns

At Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`, the attested module checker rejects two valid `Option::Some` patterns over distinct declared payload types with E0008.
The source controls change the extraction order, formal declaration order and lexical function.
Only the carrier equality of independent patterns affects admission.
The frozen language spec gives `Option<T>` the cases None and Some(T), and `Result<T, E>` the cases Ok(T) and Err(E).

The smallest tested nested trigger is two sequential opens of `Option<Option<i64>>`.
An unused parameter and one opening are admitted.
The second opening is rejected with E0008 whether written with an explicit `Option<i64>` annotation or inferred.
A structurally simple custom enum has the same discrepancy.
The KRS graph admits both scalar openings, all four mixed-carrier order controls and the enum probe.

The frozen native implementation provides a direct cause.

- `starstream-compiler/src/typecheck/builtins.rs:126–159` allocates one template variable for Option and two for Result. `builtins.rs:217–246` stores those template variables in the constructor constants and includes a TODO to freshen parameters on use.
- `starstream-compiler/src/typecheck/infer.rs:1961–2018` reads the constructor function by cloning its original type. It unifies the scrutinee with that function's result, then checks fields using the same typed constructor parameters. The constructor's stored generic parameters are never refreshed in this branch. The bare name pattern at 1808–1828 has the same issue for a constant constructor.
- The expression lookup at `infer.rs:2828–2844` instantiates lexical schemes and calls `refresh_type_params` for scoped constants. Two explicitly ascribed constructor expressions with distinct carrier types therefore pass in the same function.
- `unify` applies the current substitution at `infer.rs:4891–4892`. Enum field unification emits GeneralMismatch at 5052–5063. The persistent substitution over the original variable makes the second legitimate match compare its expected carrier with the first match's chosen carrier.
- The older message observer at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` reports “expected type bool, found i64” for the normal and formal-order-reversed controls. It reports “expected type i64, found bool” when the extraction order changes. The nested scalar source reports “expected type i64, found Option<i64>”. The ordered diagnostic codes agree with the completion-pin observer on every exact source. The relevant native functions are identical at both pins. Git records only the unrelated bitwise expression cases as changed in `infer.rs`.

These observations support a pinned native checker defect. The KRS model should keep one fresh prelude case instance per pattern and should preserve the source payload reference of its closed formal type.
A native fix can reuse `refresh_type_params` at each pattern constructor lookup and use that single fresh function instance for both its result constraint and its payload checks.
The Result argument-order controls are independent of the Option mismatch. The frozen checker admits `Result<bool, Choice>` through Err and rejects the equivalent destructuring attempt through Ok with E0025.
The completion verdicts and historical messages have separate receipts and retain their original pins.
