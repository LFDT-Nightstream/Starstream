# Pinned UTXO lifecycle execution

These two cases use the parent interpreter corpus's authored sources, checked artifacts, and ordered driver actions.
KRS executes each checked artifact. The native peer independently runs the same actions through the existing integration driver with the compiler and runtime at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

- `abi-then-plain-yield` observes the presence of `tick`, suspension at the second yield, and the removal of `tick`.
- `source-utxo-continuation` observes `count` at both suspensions and after retirement, the ordered method availability checks, and the runtime return from `read`.

The native driver's storage getter supplies the observed user fields and suspension index, and the accumulated host registrations supply method availability.
After the native host drops the UTXO context, the driver reports the shared retired checkpoint ordinal of zero and still reads the terminal user storage from the resource.
KINK compares the outcome and the full ordered observations for each unchanged parent case.

Build the observer from the repository root with the same completed native census archive used by the [graph observer](../graph/README.md).

```sh
bun semantics/starstream-krs/interpret/kink/graph/native/build.ts "$census_archive" "$utxo_oracle" --utxo-driver
```

The adapter links the unmodified integration driver from Starstream `a34f1181765c16dbb82a1f8828bc3f9d1fcec303` against the verified warm libraries.
The Rust shim re-exports the pinned code generator and supplies its private component-name helper from the verified archive, along with hex decoding for the KINK input transport.

From `semantics/starstream-krs`, use the parent typed-runtime definition and replay the scoped corpus.

```sh
leaf=interpret/kink/pinned-utxo-runtime
cp interpret/kink/definition.k "$leaf/definition.k"
STARSTREAM_PINNED_UTXO_RUNTIME_ORACLE="$utxo_oracle" "$KRS" kink compare --corpus "$leaf" --locked
```
