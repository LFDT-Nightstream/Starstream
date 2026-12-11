# Scalar effect values

This corpus reconstructs the exact six inputs from two Rust tests in the checkout, and compares them with the native runtime built from the same checkout. [Native revision](../../../native-revision.ts) [`effect_values.rs`](../../../../../starstream-proving-runtime/tests/effect_values.rs)
The wide case carries three `u64` arguments through the handler and stores the first argument in the suspended UTXO's `answer` field.
The Rust table adds `bool`, maximum `u8`, maximum `u16`, and signed `-7` results at the `i32` and `i64` widths.

The KRS observations come from the checked module graph and the interpreter's ordered raise, handler-entry, handler-return, and resume events.
The native observer reads the signature from the native checked program and reads the corresponding value roots and final `answer` from the native proving-runtime tracing harness.
The Bun projection independently derives all 24 roots from logical types and runtime values.
It packs up to four 32-bit words inline and commits wider tuples using the pinned `SSFL` schema and Nightstream `NOBJ` contract.
For the wide argument tuple, raise gathers the low and high words of import arguments 0 through 2, and handler entry gathers input words 1 through 6 into locals 1 through 3. [Template paths](../../../../../starstream-proving-runtime/src/templates.rs)
Both paths gather directly from argument values. Input word 0 at entry carries the frame id.
Both use the same ordered six low/high limbs. The frame id, effect identity and outer event chain are outside the value root.
The object commitment starts from zero, absorbs the schema header and zero-padded payload through the pinned width-12 Poseidon2 compression over the field of order `2^64 - 59`, and serializes the resulting four canonical words little-endian. Each block retains the first four permutation lanes plus the corresponding previous lanes.
The changed-value control changes the unused third argument from 9 to 4294967305, preserving its low limb. The native trace changes the raise and entry roots and preserves the return, resume and final storage.
The original tests' Wasm constraint checks, transaction circuit satisfaction, and rejection after tampering remain open.

Generate the source fixtures and prepare the KRS observations from `semantics/starstream-krs`, with `KRS` pointing at the configured executable.
Preparation records the emitted syntax, checker, and interpreter definition digests and binds each observation to its source bytes and preparation checkpoint.
Regenerate the observations after relevant semantic source changes before treating the lock replay as evidence for the new definitions.

```sh
cargo build --offline --locked --jobs 2 --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun interpret/kink/effect-values/generate.ts
bun interpret/kink/effect-values/prepare.ts
bun test interpret/kink/effect-values/flat-root.test.ts
"$KRS" kink emit --corpus interpret/kink/effect-values
bun progress.ts run interpret interpret/kink/effect-values compare --locked --jobs 2
```

Set `STARSTREAM_NATIVE_LEDGER_ORACLE` to use a separately built observer of the same checkout.
