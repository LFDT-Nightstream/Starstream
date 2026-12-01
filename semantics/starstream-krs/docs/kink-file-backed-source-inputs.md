# KINK feature request for file-backed source inputs

Starstream differential cases can need a second source file alongside the entry program.
The KRS definition parses that source at a configuration variable's declared sort, while the native adapter compiles the same source with Starstream.
At k-rust revision `69d19e5b4a`, the case manifest must include the source inline in `variables` and reference the file again as a typed `Bytes` input.
The corpus needs a separate Rust test to guarantee that both paths supply identical source.
The same issue affects module dependencies and caller-supplied UTXO providers.

## Reproduce

From `semantics/starstream-krs`, save the following as `kink/.kink-flow/borrowed-text-repro/FLOW.toml` and run `krs kink check --corpus kink/.kink-flow/borrowed-text-repro`.

```toml
[spec]
krs = { package = "starstream-krs", definition = "main" }

[corpus]
root = "../../../../.."

[[program]]
id = "borrowed-utxo-text-file"
file = "starstream-to-wasm/tests/inputs/if_abi.star"
inputs = { borrowed_utxo = { "$text-file" = "semantics/starstream-krs/kink/support/abi-argument-present.star" } }
```

The program is refused at stage `inputs` with reason `input-value`.
The diagnostic says that `$text` and `$text-file` must be supplied under `variables`, whose values must be inline strings.

## Requested behavior

Let a listed program bind a secondary source file to a grammar input and forward that same text through `given = "inputs"`.
For example, accepting `$text-file` here could parse the file at the input's declared sort and put `{"$text": "..."}` in the native request, as KINK does for the main program.
Use the corpus file containment rules and include the source contents in both sides' cache keys.
