# Original matched local UTXO imports

This comparison covers the complete callable import set for each of the 12 matched local UTXO interfaces in the original single-file WIT snapshots at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The original `empty.star` component has no local UTXO interface and supplies an absence control. [Original native wrapper](../../../../../../starstream-to-wasm/tests/snapshots.rs)

The native observer reads the `starstream:self/<resource>` interface paired with each real local UTXO export.
It verifies the distinct import resource identity, the borrowed receiver on each method, and the owned nominal result of each constructor.
Both peers verify the original source bytes, and the comparison retains each member name, role, ordered explicit parameter labels and types, and results. [Pinned UTXO observer](../original-utxos-completion-target/README.md)

The checked projection includes constructors and explicit public methods.
For methods supplied by an ABI implementation, it intersects the resolved ABI declarations in every syntactic yield list in the checked resource bodies.
A resource with no syntactic yield has an empty intersection.
The walk includes yields in both branches of a conditional, including the branch guarded by a constant condition.
This matches the scope of the native compiler's original source-level yield scan for these fixtures. [Native UTXO checker](../../../../../../starstream-compiler/src/typecheck/infer.rs)

| Exact source | Checked and native concrete import observations |
| --- | --- |
| `effect_outer_handler.star` | `TriggerUtxo` imports `new` and its always-exposed ABI method `trigger`. |
| `require_hash_preimage.star` | `RequireHashPreimage` imports `create` and its always-exposed ABI method `consume`. |
| `score.star` | `ScoreProgress` imports `new` and four always-exposed ABI methods. The concrete labels include `chips2` and `mult2`. |
| `token_attach.star` | `Holder` imports `new`. |
| `utxo_fn.star` and `utxo_main_fn.star` | `MyUtxo` imports `hello-utxo` in each component. |
| `utxo_impl_abi.star` | `MyUtxo` exports its declared implementation of `hello`. With no yield, its concrete callable import set is empty. |
| `utxo_nothing.star` and `utxo_types.star` | Each `MyUtxo` has an empty concrete callable import set. |
| `utxo_public.star` | `Counter` imports `new`, `other`, and its explicit public methods `advance` and `add`. It exports `extra` and yields the `Extra` ABI at only some syntactic yield sites. |
| `utxo_storage.star` | `MyUtxo` imports `increment` and `increment-mult`. |
| `yield.star` | `MyUtxo` imports `hello-utxo` and its always-exposed ABI method `foo`. |

The 20 matched callables comprise 11 constructors, two explicit public methods, and seven always-exposed ABI methods.
Unmatched import-only interfaces, dynamic ABI imports, token transport, and compiler-generated resource adapters have separate applicability.
The projection observes component membership regardless of which branch a guest takes.

Use the already-built completion-target UTXO observer and the same pinned SHA-256 library as the export comparison. [Observer setup](../original-utxos-completion-target/README.md)

```sh
leaf=typed-ast/kink/resource-interface/original-utxo-imports-completion-target
export STARSTREAM_UTXO_INTERFACE_NATIVE=/absolute/path/to/pinned/observer-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
