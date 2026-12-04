# Recursive record field origins

These cases match a projection expression, `input.inner.item`.
They reuse top-level record coverage to observe the field's retained type name.
Local declarations, source imports, and a local field annotated with an imported alias all end at the provider's declared spelling Inner.
Each setup has one exhaustive pattern and an E0027 partner.

The checker observer inspects the recursive source record type in the selected module's bindings.
For an accepted source it separately verifies that the two typed field projections use declaration indices and publish structural types.
The frozen module checker supplies the ordered diagnostics.
Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen checker and replay the scoped KINK comparison.
