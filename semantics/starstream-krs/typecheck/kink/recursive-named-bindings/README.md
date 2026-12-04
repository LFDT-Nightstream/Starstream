# Recursive named variant bindings

An ordinary binding must cover the initializer's type. The checker plans a recursive named variant pattern as one row of the existing variant match judgment and subtracts that row from the full enum domain. An uncovered outer constructor or an uncovered nested constructor gives `refutable-let-pattern`. A wildcard leaves its field untested. The coverage check runs after initializer and pattern typing, and uses the checked pattern tests independently of the bindings' mutability and visibility.

A positional `let … else` publishes the same row with its existing fallback. Any tag miss selects that fallback. The binding slots and field indices come from the shared pattern plan and the checked variant artifact.

The initial source is the exact `variant-nested-single` control from the annotated named binding investigation. The pinned compiler is Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. Its `starstream-compiler/src/typecheck/infer.rs` checks `exhaustiveness::missing_patterns` for bindings without a fallback. The common checker view covers 16 programs, including both enum record-payload positions, the inferred and public mutable forms, a structurally compatible nested enum, a valid fallback, and adjacent complete and incomplete matches.

The focused mutation run caught the two coverage omissions independently. The inner-alternative case killed the change that drops the nested tag test, and the outer-alternative case killed the change that drops the outer tag test.

Nested prelude constructor selection, literal tests inside named payloads, and recursive standalone record projections need separate binder support.

Run from `semantics/starstream-krs` with the native module checker available.

```sh
krs kink compare --package starstream-typecheck --definition main --corpus typecheck/kink/recursive-named-bindings --jobs 3 --locked
krs kink run --package starstream-typecheck --definition main --corpus typecheck/kink/recursive-named-bindings --full --program outer-refutable --program inner-refutable --compile-workers 2 --jobs 2
```
