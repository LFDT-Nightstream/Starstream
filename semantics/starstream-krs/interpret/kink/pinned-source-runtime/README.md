# Pinned single-file runtime

These six host-free cases share the generated input files with the parent interpreter corpus.
KRS executes the checked artifact from each case.
The native peer independently compiles its exact source bytes and invokes the same ordered script actions.
KINK compares the outcome and ordered observations, including checked signed overflow and the full U64 addition result.

Build the observer with the [graph observer recipe](../graph/README.md) and set `STARSTREAM_PINNED_SOURCE_RUNTIME_ORACLE` to the resulting executable with its adjacent provenance file.
This leaf uses the executable's `--source-run` mode.
The parent corpus retains its historical comparison rows.

From the Starstream KRS workspace, replay using the prepared typed-runtime emission:

```sh
"$KRS" kink compare --corpus interpret/kink/pinned-source-runtime --locked
```
