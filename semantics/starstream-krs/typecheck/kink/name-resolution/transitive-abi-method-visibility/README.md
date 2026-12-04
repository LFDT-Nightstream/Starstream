# Transitive concrete UTXO ABI method visibility

A bridge returns a concrete Counter declared by its provider.
The provider imports the Step ABI under a local alias and implements pulse.
Each caller selects the bridge through a named or namespace import.
Method lookup starts from the returned concrete Counter identity.

Native Starstream admits the correct argument when every syntactic yield exposes Step.
A wrong argument gives E0031 in main.star.
The same implemented method gives E0048 if Step is absent from every yield, from one conditional branch, or from a separate constructor's yield.
The pinned module checker compares admission and ordered module, code, and severity on the exact workspace files recorded in PROVENANCE.toml.

With two implemented ABIs declaring pulse, the four first-yield controls keep the implementation order fixed.
The native checker accepts only the argument type of the first ABI in the yield list and reports E0031 for the other type.
A transitive caller also succeeds when two branch yields use different local aliases of the same declaration.

A separate native component observation uses the same accepted source bytes.
Both same-name implementation sources fail during component encoding when the second pulse export collides.
The same-declaration alias workspace produces a valid component.
The checker comparisons do not require native component execution.

KRS preserves the concrete resource, ABI declaration and member in a checked concrete ABI call.
The linked interpreter uses that identity to find the implementation body.
Calls through an ABI-typed receiver and explicit host method requests still use their existing routes.

The [transitive nominal ABI-typed receiver](../transitive-nominal-members/fixtures/nominal-abi/main.star) uses the returned ABI's declared method catalogue.
The [named concrete receiver](../transitive-nominal-members/fixtures/named/main.star) uses an explicitly public method independent of yield exposure.
This corpus uses concrete resource ABI method visibility and the static graph checker.

From the Starstream KRS workspace, set KRS and STARSTREAM_MODULE_CHECK_ORACLE to the configured KRS executable and the attested frozen module checker.

```sh
leaf=typecheck/kink/name-resolution/transitive-abi-method-visibility
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked --cache "$(mktemp -d)"
```
