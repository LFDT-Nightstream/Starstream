# Graph execution

This case runs `entry`, `dependency_value`, and `leaf_value` in order from the original checked graph.
The native peer compiles the supplied source bundle with Starstream at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and invokes the three exports in one Wasmtime Store, instantiating the component for each invocation.
KINK compares completion and ordered observations.

Provide a verified observer and its adjacent `.provenance.json` file through `STARSTREAM_PINNED_GRAPH_RUNTIME_ORACLE`.
The pinned comparison requires the matching revision and executable SHA-256.
The existing workspace oracle remains available through its direct `--graph-run` command.

To link the narrow observer from the warmed native census, run from the repository root:

```sh
bun semantics/starstream-krs/interpret/kink/graph/native/build.ts "$PINNED_CENSUS_ARCHIVE" "$STARSTREAM_PINNED_GRAPH_RUNTIME_ORACLE"
```

`PINNED_CENSUS_ARCHIVE` is the frozen 435-test native census archive with the reduced locked workspace, `wasm-runtime.log`, and its debug target.
The builder verifies the pinned native sources and resolved package identities, then selects the libraries used by the retained multifile test.
It compiles and links only the observer.

From the Starstream KRS workspace, replay the comparison with the already emitted typed-runtime definition:

```sh
"$KRS" kink compare --corpus interpret/kink/graph --locked
```
