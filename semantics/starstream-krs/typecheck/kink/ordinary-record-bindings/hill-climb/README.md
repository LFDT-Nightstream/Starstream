# Ordinary record binding coverage

Three existing source cases reach the ordinary record-binding coverage dispatcher.
The canonical nested binding uses its declared record names and covers the full value domain.
The structurally equivalent foreign record constructor is refutable (E0057).
The Boolean subject fails type checking (E0008) before record coverage can proceed.

The [provenance receipt](PROVENANCE.json) records the exact native diagnostics and
five previously uncovered equations applied in KRS. The source files and native
comparison owners remain the [record binding corpus](../FLOW.toml) and the
[enum payload record binding corpus](../../enum-payload-record-bindings/FLOW.toml).

From the Starstream semantics workspace, run the source patterns with
`"$KRS" kink query --corpus typecheck/kink/ordinary-record-bindings/hill-climb --full`.
