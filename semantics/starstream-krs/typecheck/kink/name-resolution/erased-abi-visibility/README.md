# Visibility and disclosure on an erased UTXO

These authored controls check a single method call on an erased UTXO before and inside an ABI narrowing.
A concrete Counter can call its always-exposed Configure implementation directly.
A handle erased to Utxo first needs the selected ABI, and the narrowed view offers only that ABI's own methods.
Calling Configure.write through that view accepts the private i64 actual and rejects a bool actual.
The implementation's public formal allows the storage write.
Removing its public marker yields a storage-disclosure error.

The [native observations](NATIVE-RECEIPTS.json) preserve the exact sources and diagnostics from frozen Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The KINK admission projection compares the corresponding diagnostic categories on the same source bytes.
The ABI method declaration specifies parameter types. Formal visibility is written in the implementation.
These methods do not resume the constructor, and the sources exercise no alias or branch-join lifetime behavior.

Run from `semantics/starstream-krs` with the configured KRS executable and the attested `STARSTREAM_MODULE_CHECK_ORACLE`.

```sh
leaf=typecheck/kink/name-resolution/erased-abi-visibility
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
