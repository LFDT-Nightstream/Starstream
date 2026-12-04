# Checked UTXO constructors

The required KINK check compares the first native diagnostic family or acceptance on the same 18 source inputs.
The cases cover empty constructors, written result annotations, declaration-order type resolution, duplicate constructor names, public member collisions, and a call that returns its declared UTXO type.

The parser preserves both omitted and written results.
The declaration pass first checks constructor parameter and result annotations and recovers using its existing ordered signature diagnostics.
The member check rejects a written result with E0043 once its header annotations resolve.
With repeated formal names, a written unit result still gives E0043 and an unknown result annotation gives E0011.
An omitted result gives the constructor body its unit context.

When the result is omitted, the pinned native checker accepts repeated formal names and resolves a reference to the last formal.
The KRS checker currently rejects the repeated name.
The [language specification](../../../../../docs/language-spec.md#functions) gives no rule for repeated formal names.
This comparison covers diagnostic ordering when a result annotation is written.

Accepted KRS cases require a checked module graph.
The signature-error cases also require a signature diagnostic for the constructor in that module.
Both observers receive the same fixture bytes through the diagnostic source transport.
The [graph-checker corpus](graph/README.md) uses four of these sources for exact state patterns and mutations of the signature rules.

Use the native graph-check oracle for the Starstream pin.
From `semantics/starstream-krs`:

```sh
krs kink compare --corpus typecheck/kink/utxo-constructors --jobs 2 --locked
```
