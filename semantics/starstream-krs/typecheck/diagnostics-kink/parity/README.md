# Independent diagnostic family comparisons

The compiler diagnostic inventory pins the native reference and separates compiler error families from additional obligations about rendering, order, and source attribution.
This flow reuses its source fixtures.
Each checker supplies a diagnostic family or accepts the program, and the required `static-diagnostic-family` check compares the two answers.
The diagnostic transport supplies the input and result types. Per-implementation views against its empty observation are report-only.

The KRS adapter runs the standalone checker for single-file input and the graph checker for workspace fixtures.
The native adapter runs the compiler's graph typechecker and reads its structured rejection reason.
The projection keeps the diagnostic phase and code. Use the parent diagnostic snapshot flow for message text and source locations.
The ledger-runtime flow supplies the public-key record and runtime signature from native ledger WIT. The token-runtime flow uses the checker’s built-in `Token` ABI and the standard `TokenReleased` effect. The report can count independent family witnesses from all three flows. [Ledger-runtime flow](../ledger-runtime/FLOW.toml) · [Token-runtime flow](../token-runtime/FLOW.toml)

```sh
cache=$(mktemp -d)
"$KRS" kink compare --corpus typecheck/diagnostics-kink/parity --cache "$cache" --output json > /tmp/starstream-diagnostic-parity.json
"$KRS" kink compare --corpus typecheck/diagnostics-kink/ledger-runtime --cache "$cache" --output json > /tmp/starstream-ledger-diagnostics.json
"$KRS" kink compare --corpus typecheck/diagnostics-kink/token-runtime --cache "$cache" --output json > /tmp/starstream-token-diagnostics.json
bun typecheck/diagnostics-kink/parity/report.ts /tmp/starstream-diagnostic-parity.json /tmp/starstream-ledger-diagnostics.json /tmp/starstream-token-diagnostics.json
```
