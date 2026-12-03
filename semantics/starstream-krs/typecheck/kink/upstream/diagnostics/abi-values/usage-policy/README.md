# ABI narrowing usage policy controls

The pinned native checker is Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The E0049 guide forbids a second call on a narrowed variable and recommends a fresh `if … is` before another call.
The native tracker matches single-segment receiver spellings. KRS records the static use of each lexical narrowing site. [Pinned rule](../../../../../../../../docs/errors/E0049.md), [native tracker](../../../../../../../../starstream-compiler/src/typecheck/infer.rs#L3797), [KRS rule](../../../../../src/abi.rs#L282)

The two `alias-*` fixtures differ only in the local alias's name and its use. Native admits `view` and reports E0049 for `x` after a direct call on the narrowed variable.
The snapshots record those answers independently of the KRS queries.
Both KRS queries require the direct call and alias initializer to originate at argument 0 and ABI `A`, and the second call to use the local slot created by that initializer.

| Control | Shared checker observation |
| --- | --- |
| `exclusive-direct` | E0049 for two direct sites in mutually exclusive branches |
| `loop-one-site` | One inherited call site admits |
| `loop-two-sites` | Adding one direct call site reports E0049 |
| `loop-dead-two` | Two sites under a constant-false loop condition report E0049 |
| `loop-rechecked` | A fresh probe inside the loop admits |

The one-site and two-site fixtures are read from the existing shadowing corpus. The generator verifies the sole added call in that pair and the alias-only change in the spelling pair.
Separate checked graph queries identify whether the ABI probe is outside or inside the loop.
These observations are about source sites and checked artifacts. The policy for sharing a validity proof through aliases and calls, merging mutually exclusive paths, and using an inherited proof across loop iterations remains open.

From the language workspace, configure `KRS` and `STARSTREAM_NATIVE_ORACLE` for the pinned checker and run:

```sh
leaf=typecheck/kink/upstream/diagnostics/abi-values/usage-policy
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --locked
```
