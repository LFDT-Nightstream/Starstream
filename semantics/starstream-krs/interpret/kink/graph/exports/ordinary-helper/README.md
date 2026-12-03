# Ordinary helpers and the coordination-script interface

These cases use the exact entry and helper sources from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Original multifile test](../../../../../../../starstream-to-wasm/tests/multifile.rs)

The native observer compiles the fixture and inspects the component's actual coordination-script interface.
The `run` lookup succeeds and calls the imported helper to return `42`.
The `add` lookup exercises the same public boundary with valid helper arguments.
The native observer reports `unknown-export` when the native interface and lookup both establish absence.
KINK compares that refusal with the KRS export lookup's classified reason.
The KRS pattern checks that the linked image retains the internal helper and publishes only `run`.

Run these commands from `semantics/starstream-krs` with `KRS` set to the configured executable.

```sh
cargo build --offline --locked --jobs 2 --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun interpret/kink/graph/exports/ordinary-helper/generate.ts
"$KRS" kink emit --corpus interpret/kink/graph/exports/ordinary-helper
bun progress.ts run interpret interpret/kink/graph/exports/ordinary-helper compare --locked --jobs 2
bun progress.ts run interpret interpret/kink/graph/exports/ordinary-helper query --locked
```

Set `STARSTREAM_NATIVE_LEDGER_ORACLE` to replay against a separately built observer using the pinned native sources.
