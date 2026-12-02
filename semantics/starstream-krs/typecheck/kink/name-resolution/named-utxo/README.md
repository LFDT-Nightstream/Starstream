# Named UTXO import

The checker resolves `import { Counter }` across the exact upstream `public_utxo` workspace. The local type binding keeps the `counter.star` declaration identity. The checked graph calls `counter.star::Counter::new` and `counter.star::Counter::value` through that owner.
[Exact entry](../../../../../../starstream-to-wasm/tests/multifile/public_utxo/main.star) · [Exact dependency](../../../../../../starstream-to-wasm/tests/multifile/public_utxo/counter.star) · [Checked artifact assertions](generate.ts)

The comparison checks completion and the ordered scalar events of the original embedded test. Both runtimes emit `Value(42)`. A KINK query separately checks the interpreter's constructor and method calls and the suspended Counter with its advertised method. Native output-context debug snapshots use the upstream snapshot corpus.
[Comparison and query lock](kink.lock) · [Native snapshot corpus](../../../../interpret/kink/upstream/FLOW.toml)

From the Starstream KRS workspace after building the native oracle and configuring KRS:

```sh
KRS="$KRS" bun typecheck/kink/name-resolution/named-utxo/generate.ts
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/named-utxo --locked
"$KRS" kink query --corpus typecheck/kink/name-resolution/named-utxo --locked
```
