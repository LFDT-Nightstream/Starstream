# Native tree-walker bitwise assertions

The seven cases reproduce `starstream-interpreter/src/lib.rs::eval_bitwise` at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`. Each checked expression preserves the native operation and the width of both literal operands and the result.
The pinned adapter converts that expression into a native `TypedExpr` and calls `eval` with empty locals, as the Rust test does.
KINK compares completion and the typed scalar return. The patterns independently require the result of each original assertion.

| Assertion | Case | Expression | Return |
| --- | --- | --- | --- |
| `eval_bitwise/1` | `bit-and-i64` | `i64 12 & 10` | `8` |
| `eval_bitwise/2` | `bit-xor-i64` | `i64 12 ^ 10` | `6` |
| `eval_bitwise/3` | `bit-or-i64` | `i64 12 \| 10` | `14` |
| `eval_bitwise/4` | `shift-left-i64-sign` | `i64 1 << 63` | `-9223372036854775808` |
| `eval_bitwise/5` | `shift-right-i64-negative` | `i64 -8 >> 1` | `-4` |
| `eval_bitwise/6` | `shift-right-u8-logical` | `u8 128 >> 1` | `64` |
| `eval_bitwise/7` | `shift-left-i8-sign` | `i8 1 << 7` | `-128` |

The shared adapter's `bitwise` feature enables the native operators introduced at this reference. The parent corpus keeps its historical reference and adapter defaults.
These direct typed expressions exercise tree-walker evaluation. Source checking and Wasm execution have their own comparisons.

From `semantics/starstream-krs`, supply a prepared archive at the reference above and use the normal pinned `KRS` executable.

```sh
leaf=interpret/kink/native-interpreter/bitwise
export STARSTREAM_NATIVE_INTERPRETER=/absolute/path/to/bitwise-oracle
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_NATIVE_INTERPRETER"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
```
