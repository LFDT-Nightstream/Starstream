# Native tree-walking interpreter

The six cases exercise the three upstream Rust selectors `eval_math`, `eval_locals`, and `divmod`. The comparison observes completion and ordered scalar returns. The native adapter receives the same checked program and invocations as KRS, translates their integer and unit expressions to native typed blocks, and calls the native interpreter's public `eval` API. The two local-binding calls observe the unit result and the resulting value of `bar`. The typed fixture initializes `bar` with integer zero and overwrites it before reading. [Upstream tests](../../../../../starstream-interpreter/src/lib.rs) · [Flow](FLOW.toml) · [KRS expectations](EXPECTATIONS.toml)

The reference run used Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. From `semantics/starstream-krs`, set `STARSTREAM_PINNED` to an archive of that revision and build the corpus-local adapter there.

```sh
native_dir=semantics/starstream-krs/interpret/kink/native-interpreter/native-oracle
test -n "$STARSTREAM_PINNED"
mkdir -p "$STARSTREAM_PINNED/$native_dir/src"
cp interpret/kink/native-interpreter/native-oracle/Cargo.toml \
   interpret/kink/native-interpreter/native-oracle/Cargo.lock "$STARSTREAM_PINNED/$native_dir/"
cp interpret/kink/native-interpreter/native-oracle/src/main.rs "$STARSTREAM_PINNED/$native_dir/src/"
native_target=$(mktemp -d)
CARGO_TARGET_DIR="$native_target" cargo build --locked --release \
  --manifest-path "$STARSTREAM_PINNED/$native_dir/Cargo.toml"
export STARSTREAM_NATIVE_INTERPRETER="$native_target/release/starstream-native-interpreter-oracle"
```

With the configured `KRS` executable, check both saved evidence sections.

```sh
bun progress.ts run interpret interpret/kink/native-interpreter compare --locked
bun progress.ts run interpret interpret/kink/native-interpreter query --locked --no-explain
```

The pinned Rust harness checks the original assertions through the interpreter API and its private block and local state.

```sh
cargo test --manifest-path "$STARSTREAM_PINNED/Cargo.toml" --locked --release \
  -p starstream-interpreter --lib -- --exact eval_math eval_locals divmod
```
