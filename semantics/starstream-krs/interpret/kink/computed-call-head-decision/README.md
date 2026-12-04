# Computed call head decision probes

The same five authored sources run through the KRS checker and interpreter and the completion-target native compiler and Wasmtime.
The embedded test emits the observed helper result as an i64 application event.
The grouped named control emits 4 on both sides.
The plain block, trapping block, returning block and same-target conditional emit 4 natively.
KRS refuses all four computed heads during checking with the `body-form` reason.
The comparison records these four differences while the language decision remains open. [Language review](../../../docs/open-language-decisions.md#which-expressions-can-be-called)

Use the pinned observer from the disclosure corpus.
The runner verifies the source bytes and the observer's pinned provenance before executing the selected embedded test. [Pinned observer](../disclosure-execution/README.md)

```sh
leaf=interpret/kink/computed-call-head-decision
export STARSTREAM_COMPUTED_CALL_NATIVE=/absolute/path/to/pinned/observer-directory
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
