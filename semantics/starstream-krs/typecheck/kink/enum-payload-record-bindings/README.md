# Records inside enum bindings

The required peer compares the module-attributed diagnostics of frozen Starstream and the KRS checked graph on identical source bytes.
On admission, the KRS observer requires a published typed module graph.
The [native receipt](NATIVE-RECEIPT.json) pins the source contents, observer executables, ordered diagnostics and guest event vectors.

The cases cover named and positional variant payloads, ordinary and refutable bindings, nested and mutable record fields, and diagnostic order.
Competing-origin cases distinguish two structurally equal enum types whose payloads name different record declarations.
The explicit type annotation determines which constructor covers the field.

The [guest corpus](../../../interpret/kink/enum-payload-record-bindings/FLOW.toml) uses the embedded tests from the same fixtures.
It compares ordered event values across native guest execution and the KRS interpreter, including successful bindings and the diverging fallback.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker for the checker corpus.
Set `STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE` to the pinned disclosure observer directory for the guest corpus.

Run from `semantics/starstream-krs` with the completion-pinned KRS binary.

```sh
checker=typecheck/kink/enum-payload-record-bindings
guest=interpret/kink/enum-payload-record-bindings
"$KRS" kink compare --corpus "$checker" --locked
"$KRS" kink compare --corpus "$guest" --locked
"$KRS" kink query --corpus "$checker/hill-climb" --no-explain --locked
"$KRS" kink run --corpus "$checker/hill-climb" --full --locked
```
