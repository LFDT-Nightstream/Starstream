# Record let-else fallback in the KRS guest

The guest witness uses the same source files as the [frozen native shadow observations](../README.md).
The adapter checks the fixture bytes, elaborates the ordinary module graph, and selects the embedded test by its checked declaring module, description and ordinal.
The snapshots retain the source digest and the two ordered `Observations::Value` payloads from guest execution.

| Case | KRS guest events | Frozen native observation |
| --- | --- | --- |
| `record-fallback-shadow` | `[43, -7]` | `[43, 0]` |
| `record-fallback-shadow-distinct-type` | `[43, 11]` | Component validation reports `type mismatch: expected i32, found i64`. |

The first event in each guest run uses the successful pattern binding.
The second reads the outer parameter on fallback.
The distinct-type fixture uses the outer Boolean condition to choose `11`.
The KRS and native snapshots are captured in their respective leaves.

From `semantics/starstream-krs` with the joined checker and guest available:

```sh
"$KRS" kink compare --corpus interpret/kink/variant-let-else-shadow/guest --jobs 2 --locked
```
