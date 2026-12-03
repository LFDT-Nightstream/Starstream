# Imported ABI registration in the guest

Both subjects receive the same complete source workspace.
KRS elaborates it with the canonical syntax and checker, executes the checked constructor and requested resource methods, then reads each suspension's ordered advertised methods.
The native subject compiles the same source at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and calls the constructor and methods in Wasmtime.
The pinned runtime test host stores each registered method digest in call order and clears the vector on resume. The observer reads that vector after each call and decodes names against the actual component exports.
The existing source-fixture KINK transport carries both projected answers in its text observation cell.

| Case | Ordered capability sequences |
| --- | --- |
| `ordered-same-spelling` | `third, fourth, first, second` |
| `two-aliases-same-declaration` | `apply` |
| `imported-empty-marker` | Empty |
| `ordered-resume` | `third, fourth, first, second, advance` → `first, second, advance` → `first, second, third, fourth, advance` |

The first three cases reuse the unchanged checked ABI exposure sources and companions.
The authored `ordered-resume` control reuses their declaration modules and reaches three suspensions on one UTXO. Its middle phase resolves a second alias to the same ABI and puts a marker before it. Its last phase reverses the relative order of the two nonempty ABI declarations.
The projection observes registration order. Static declaration identity and implementation body order are independently compared in the checker exposure corpus. Duplicate native method exports are a separate code generation refusal.

From `semantics/starstream-krs` with the configured KRS:

```sh
leaf=interpret/kink/abi-exposure
bun "$leaf/build-native.ts"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```

`STARSTREAM_PINNED_REPO` can reuse a verified pinned source archive for the native build. `STARSTREAM_ABI_EXPOSURE_RUNTIME_ORACLE` can select an existing executable from that pin.
