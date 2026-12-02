# Record KCore registry readings in KRS case batches

`krs cases` rejects the Starstream host suspension and reply cases when execution records KCore registry readings.
The affected readings are `constructor-term-value-count`, `functional-attribute-meaning`, and `hookless-token-literal`.
The same cases produce the expected suspension, resumed value, and rejected reply in individual `krs run --case` runs.

Preserve the registry readings and their identity in each batch case record so that the batch and individual commands can report the same executions.
The reproduction uses the existing host corpus. [Host cases](../interpret/kink/host/FLOW.toml)

The same limitation affects a static refusal. Save this case and run it with
`--package starstream-typecheck --definition main`.

```toml
[[case]]
name = "resume-in-test"
inputs.pgm = { "$text" = "test \"resumes\" {\n    resume;\n}\n" }
```

`krs cases` refuses the record because it took registry readings.
`krs run --case resume.toml#resume-in-test --output end` reports the semantic
refusal `resume-outside-method`. The locked KINK comparison exercises the same
source against native E0061. [Original checker cases](../typecheck/kink/upstream/diagnostics/batched/FLOW.toml)
