# Typed Core Wasm bitwise operator execution corpus

Exercises `&`, `^`, `|`, `<<`, and `>>` end-to-end across:
- `starstream-interpreter-guest` (KRS `syntax` -> `typecheck` -> `interpret`)
- `wasm-krs-core-guest` (KRS `syntax` -> `typecheck` -> `emit-wasm:core` -> `wasm-krs:main`)
- `typed-core-guest` (KRS `emit-wasm:core` -> WAT -> Bun WebAssembly)
- `pinned-native-core-guest` (Rust `starstream-compiler` + `starstream-to-wasm` -> Wasmtime)

Cases cover Rust-style operator precedence (`+` > `<<` > `&` > `^` > `|`),
`i64` bit-level truncation on `1 << 63`, arithmetic sign-extending right shift
on negative `i64` values, and checked out-of-range shift traps (`b < 0` and
`b >= 64`).
