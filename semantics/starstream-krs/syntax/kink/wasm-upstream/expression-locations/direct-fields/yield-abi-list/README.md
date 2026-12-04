# Yield ABI list identifier ranges

The authored parser fixture `yield(Cap, Other,);` verifies that the ABI list publishes two typed identifier occurrences.
The native and KRS peers agree on `Cap` at `[22, 25)` and `Other` at `[27, 32)`.
The trailing comma belongs to the list production and is outside both identifier ranges.

KRS identifies the enum and variant from the final two segments of the resolved production declaration.
The ABI list lives in the `abi` module.
Its two node forms expose the current identifier and, as applicable, the rest of the list.

Use the same pinned environment as the [original direct field comparison](../README.md).

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/direct-fields/yield-abi-list
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
