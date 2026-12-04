# Open lexical carrier executable boundary

Each fixture preserves its parent checker fixture byte for byte and appends the same embedded test that reaches `choose`.
The input adapter verifies the original prefix, the appended suffix, and the exact fixture bytes before invoking either implementation.

| Source | Frozen native checker | Frozen native lowering | KRS checked graph |
| --- | --- | --- | --- |
| `catchall-mixed-widths.star` | No diagnostics | Exit 101, unreachable-code panic at `starstream-to-wasm/src/lib.rs:1224:29` | Unsupported `polymorphic-lexical-carrier`, no module diagnostics |
| `catchall-shared-widths.star` | No diagnostics | Exit 101, the same lowering panic | Unsupported `polymorphic-lexical-carrier`, no module diagnostics |
| `separate-constructors-mixed-widths.star` | No diagnostics | Exit 1, compile error for unresolved `Var` during core lowering | Unsupported `polymorphic-lexical-carrier`, no module diagnostics |

The two required KINK views capture each implementation's own stage observation.
The native view retains checker admission and its later lowering result.
The KRS view records the ordinary checked graph's refusal before executable artifact publication.
The lock verifies those six records against separate snapshots.
Guest execution for the three open carriers remains unverified.
The [parent corpus](../README.md) provides a closed-carrier guest comparison.

The native observations are pinned to Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Each snapshot binds the SHA-256 of the exact input bytes.
Native snapshots also bind the checker executable and the source and executable of the disclosure observer.
The panic projection preserves the exact location and message and drops the changing thread identifier.
The compile-error projection preserves the diagnostic stderr.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the prepared frozen module checker and `STARSTREAM_DISCLOSURE_NATIVE` to the pinned observer directory.
The pinned module checker build uses `bun typecheck/kink/upstream/checked-facts/build-native.ts --revision 583a8b2511f3ada84e9d10e2977b357e8bbc468a typecheck/kink/name-resolution/native-check.rs <output-binary>`.
The disclosure observer can be prepared using `bun interpret/kink/disclosure-execution/build-native.ts <pinned-archive> <output-directory>`.

```sh
leaf=typecheck/kink/prelude-tuple-payload-let-else/known-boundaries/generalization/match-catchall/executable-boundary
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
