# Private UTXO helper execution

The script creates two UTXOs with different stored values and calls their public getter.
Each getter invokes the same lexically resolved private helper.
The native and KRS peers compare the ordered application event payloads, which read back 35 and 50.
KRS additionally observes each event from its corresponding UTXO instance and checks that each suspension advertises only the public getter.

The resume case calls a private helper that resumes the constructor.
Both peers observe the public caller emit `Continued` after the private call returns.
KRS also checks that the resumed constructor retires the same UTXO.

The native observer runs the original script through the embedded invocation adapter.
Its scalar events carry event identity and values.
The KRS guest trace supplies instance attribution and method capabilities.
A separate scalar export probe called each getter and then closed both UTXOs. KRS recorded both retirements. The native graph-run adapter returned `could-not-apply` with `runtime resource table is populated`. The embedded script comparison observes application events without asserting native resource-table cleanup. [Static corpus](../../../../typecheck/kink/name-resolution/private-utxo-methods/README.md)

From `semantics/starstream-krs`, with the native oracle built and `KRS` set:

```sh
bun interpret/kink/graph/private-utxo-methods/generate.ts
bun progress.ts run interpret interpret/kink/graph/private-utxo-methods compare --locked
```
