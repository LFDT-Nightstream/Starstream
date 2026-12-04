# Pinned Cardano context execution

The two cases share the generated source, actions, checked artifact and ordered host replies with the parent interpreter corpus.
The native adapter independently compiles each source and supplies the same replies to the Wasmtime host fixture.
It records the actual host calls before recording each script result.
The fixture validates request IDs and requires every supplied reply to be consumed.

Build the observer with the [graph observer recipe](../graph/README.md) and set `STARSTREAM_PINNED_CARDANO_RUNTIME_ORACLE` to the resulting executable with its adjacent provenance file.
This leaf uses the executable's `--cardano-run` mode.

From the Starstream KRS workspace, replay using the prepared typed-runtime emission:

```sh
"$KRS" kink compare --corpus interpret/kink/pinned-cardano-runtime --locked
```
