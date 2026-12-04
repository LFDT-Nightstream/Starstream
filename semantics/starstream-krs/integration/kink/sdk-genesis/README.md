# SDK genesis compiler artifact

The original SDK test compiles an extended Score source under the entry name `score.star`.
The captured component matches on two fresh compiler instances.
The frozen SDK digest function and an independent SHA-256 calculation agree, and the SDK codec round-trips the exact 32 digest bytes.
[Original selectors and capture identities](../../../docs/sdk-genesis-fixture.toml)

From the repository root, pass the frozen source tree, the attested compiler WebAssembly and a scratch output directory.

```sh
bun semantics/starstream-krs/integration/kink/sdk-genesis/capture-compiler.ts \
  "$frozen_source" "$compiler_wasm" "$capture_directory"
```

The script writes `score.component.wasm` and `contract.sha256`.
Those files are inputs for the original one-script ledger startup and missing imported-contract observations.

The decoded [native observer](observe-native.rs) verifies the component and raw digest before invoking `Ledger::with_genesis`.
It reads the initial output vector and block count directly from the returned ledger and repeats startup with an empty import map.
The [saved observation](native-decoded.json) is bound to the executed harness and completion pin. [Native provenance](NATIVE-PROVENANCE.toml)

For native replay, add the observer under `starstream-ledger/src/server/genesis/sdk_genesis_observer.rs` in a frozen source tree.
Declare the module under `#[cfg(test)]` in `starstream-ledger/src/server/genesis.rs` and add the workspace `serde_json` as a ledger dev-dependency.
Select the library test `server::genesis::sdk_genesis_observer::observe_decoded_sdk_genesis` with the recorded features and pass the compiler capture directory as `STARSTREAM_SDK_GENESIS_CAPTURE`.
The [assertion registry](../../../docs/sdk-genesis-fixture.toml) records the SDK delivery and configuration claims at their native boundary.

## Decoded KINK comparison

The two cases use the exact extended `score.star` source and commit the compiler capture digest in the input.
The native peer checks the attested executable, relaunches the decoded startup observer, and verifies its full observation before projection.

The KRS success peer runs the selected zero-argument `example` export on the checked source.
It compares one live ScoreProgress output, its suspension point, its stored chips and multiplier, and its method capability hashes.
The KRS ledger separately requests the captured component from the exact import map.
The physical native output is then supplied as an opaque backend reply.
The ledger publishes that reply and the read facets return the genesis vector, index zero, the absent index one, and absent block zero for the empty initial block vector.
This physical readback checks preservation of the supplied snapshot.
The independent guest observation covers logical execution.

Both missing-import peers use the same contract digest and an absent startup import.
The native projection checks the canonical digest in the error.
The KRS projection checks the decoded refusal and raw digest.

The [completion receipt](completion-target.toml) identifies the locked comparison and the assertion registry.

Set `STARSTREAM_SDK_GENESIS_CAPTURE` to the compiler capture directory and `STARSTREAM_SDK_GENESIS_NATIVE` to the attested native executable.
From `semantics/starstream-krs`, run the scoped comparison with the configured KRS CLI:

```sh
krs kink compare --corpus integration/kink/sdk-genesis
krs kink compare --corpus integration/kink/sdk-genesis --locked
```
