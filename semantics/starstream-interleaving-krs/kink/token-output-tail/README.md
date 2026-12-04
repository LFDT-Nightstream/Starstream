# Token output storage after scheduling

The input is the unconsumed suffix of one token's process history.
The pinned scheduler's token output scan requires the suffix to contain exactly one token storage getter.
A different suffix returns the process index and the number of remaining steps.
The token getter's separate Quint rule checks its interface, storage and ownership after a scheduler supplies that step. [Pinned native scheduler](../../../../starstream-interleaving-spec/src/interleaver.rs#L162) · [Quint getter corpus](../token-finalization/README.md)

The [saved capture](capture.json) comes from the [distinct-coordinator transfer fixture](../../../starstream-krs/integration/kink/loaded-token-transfer/traced/README.md) at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Its guest test host records detach from holder 0 and attach to holder 1.
The coordinator's decoded history has an upcast from handle 1 to 4 and an attach of handle 4 to handle 3.
There is no detach import event. The token callback for detach decodes as an ordinary call entry and return.
The native scheduler consumes these two steps during its attach dispatch.
Token process 3 then reaches the output scan with `EnterAttach`, `Return`, and `GetTokenStorage` pending. Both implementations report `MissingStorageRead` for process 3 with three steps remaining.
The separate same-instance fixture still refuses while decoding traces. [Native trace refusals](../../../starstream-krs/integration/kink/loaded-token-transfer/traced/README.md)

The authored controls change only the token process's suffix.
The first removes the two pending callback steps and preserves the native getter, which reports interface 0 and storage `[1, 0, 0, 0]`.
The second retains an ordinary return alone, which produces `MissingStorageRead` with one step remaining.
The successful scheduler control confirms the ordinary detach callback entry and return were consumed during attach dispatch.
It constructs a statement output for holder 1 mechanically, while the loaded token's prior owner remains in the statement input.

The pinned Quint transition still requires a detached token before attach.
Full attached token replay needs a native event and ownership transition for detach, matched callback entry and return, and corresponding verifier and circuit constraints.
The pinned ledger server separately rejects both token imports. Its public proof path supplies empty token vectors. [Quint attach](../../../../starstream-interleaving-spec/spec/starstream.qnt#L743) · [Ledger host](../../../../starstream-ledger/src/server/runtime.rs#L126) · [Ledger proof input](../../../../starstream-ledger/src/client/runtime/transaction_proof.rs#L226)

The three native comparisons and the three KINK result patterns pass. Both authored mutations are killed by the captured transfer. The syntax inventory leaves `Step::Other` open because the rule matches a singleton getter and handles every other suffix through its fallback. The isolated return comparison covers that fallback. [KINK lock](kink.lock)

Run from `semantics/starstream-interleaving-krs` with `KRS` configured.
The observer reruns the pinned Rust scheduler on the saved decoded histories and uses the two holders' original `consume` method registration.
The four source digest checks bind the capture to the original payment and token contracts and the exact setup and transfer scripts.

```sh
pin=87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a
archive=$(mktemp -d)
scratch=$(mktemp -d)
git -C ../.. archive "$pin" | tar -xf - -C "$archive"
leaf=kink/token-output-tail
export STARSTREAM_TOKEN_OUTPUT_ORACLE="$scratch/token-output-oracle"
bun "$leaf/build-native.ts" "$archive" "$STARSTREAM_TOKEN_OUTPUT_ORACLE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
"$KRS" kink query --corpus "$leaf" --locked --no-explain
"$KRS" kink run --corpus "$leaf" --locked
"$KRS" kink coverage --corpus "$leaf" --locked
```
