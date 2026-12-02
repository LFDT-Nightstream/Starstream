# Original Option and Result fixture at runtime

Both cases use the pinned `option_result.star` source at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The generator checks all four helper return layouts and constructor tags, the nested Option field in the record parameter, and the separate Result parameter.
It obtains the complete native core WAT from the existing native compiler observer and verifies equality with the pinned snapshot section.
Wasmtime executes the core module with only its trailing component-type metadata removed for the core text parser.

The two cases pass `Thing { x: Some(-17) }` with `Err(false)` and `Thing { x: None }` with `Ok(11)`.
Both check normal completion and a Unit result.
The original export calls helpers and discards their results, so these observations concern its completion on the two inputs.
The authored helper probes have separate provenance for the individual payload results.

Run from the configured Starstream KRS workspace with the aggregate native compiler oracle and the Wasmtime CLI available.
Use `STARSTREAM_REPOSITORY` when building the KRS model in a separate scratch workspace, and `STARSTREAM_NATIVE_ORACLE` to locate the existing native compiler observer.

```sh
bun interpret/kink/option-result/generate.ts
"$KRS" kink compare --package starstream-interpret --definition run --corpus interpret/kink/option-result --locked --jobs 2
```
