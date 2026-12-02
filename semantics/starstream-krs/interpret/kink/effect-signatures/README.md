# Imported and compound effect signatures

Both original diagnostic fixtures are fed from the existing source files. The native oracle was built at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

| Source | Pinned native observation | KRS guest observation |
| --- | --- | --- |
| `codegen/imported-effect-handler.star` | The source checker accepts the program. Native code generation rejects the clause with `effect handler unknown`. | Opens and closes a handler scope for `starstream:effects/std::token-released`, then returns. |
| `component/option-effect-return.star` | The source checker accepts the program. The declared import and core Wasm disagree on the function signature during component validation. | Raises `events::probe` and traps as unhandled. |
| `handled-option-result.star` | Authored guest control. | The handler returns `Some(42)` at type `Option<i64>`, the continuation resumes with that typed value, and the script emits `42`. |

The native snapshots preserve the rejection phase and identity of the reported mismatch. The guest patterns check scope lifetime, unhandled-effect behavior, and the typed value crossing a handled effect. Component serialization and host lifting of those values are separate boundaries.

Run from `semantics/starstream-krs` with `KRS` and a native oracle configured.

```sh
leaf=interpret/kink/effect-signatures
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
"$KRS" kink query --corpus "$leaf" --locked
```

For pinned replay, set `STARSTREAM_EFFECT_SIGNATURE_ORACLE` to the executable that accepts a source path and reports the native compilation stage. The recorded local executable is `integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-effect-signature-probe`. The standard `STARSTREAM_NATIVE_ORACLE --diagnostics` adapter can also reproduce the normalized snapshots. [Native diagnostic corpus](../../../typecheck/diagnostics-kink/README.md)
