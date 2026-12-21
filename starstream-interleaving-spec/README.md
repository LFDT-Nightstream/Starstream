# starstream-interleaving-spec

This package contains a Quint specification for the Starstream interleaving
proof circuit.

The corresponding WIP circuit is in `starstream-interleaving-prover`; the
previous implementation is in `starstream-interleaving-proof-legacy`.

Note that while the specification is designed as a reference for a zk circuit,
it is also in a way a specification of the runtime, since those are necessarily
coupled.

However, this specification is about the ABI and transaction semantics, and not
really about mechanisms. So this doesn't intend to model neither of:

- WASM execution or semantics
- WIT types (control flow irrelevant types are represented as the opaque
StarstreamValue type: a four-field opaque root, represented in Quint as four
centered signed field representatives to stay within its evaluator's integer range).
- Circuit encodings

The goal however is for every quint action to be mapped to a semantic "opcode"
in the circuit, roughly to a single step of execution.

## Checking the exported circuit in Lean

From the repository root, run:

```sh
starstream-interleaving-prover/lean/check.sh
```

The script needs Cargo and Elan. `starstream-interleaving-prover/lean/` is a
Lake project that requires Nightstream's `pgl_application` Lean package from
`.deps/nightstream`, the checkout Cargo builds against. The script fetches it
at the revision in `nightstream.rev`, so the exporter and the Lean definitions
it targets come from one tree. After changing `nightstream.rev`, run
`lake update pgl_application` in `lean/` and `lake update starstream_interleaving`
in `quint-lean/` if Nightstream's own Lean dependencies changed.
It exports the prover's one-step relation, memory ports and continuity links
into `lean/StarstreamCircuit/` (ignored by git) and builds the proofs.

Lake's dependencies are kept in `lake-packages` inside the shared git directory,
so all worktrees reuse one copy of Mathlib. Set `STARSTREAM_LAKE_PACKAGES` to
keep them elsewhere. Relative paths resolve from the invoking directory. An
existing worktree-local `.lake/packages` directory is reused by default.

### Reviewing the proof

`StarstreamCircuit.rangeObligations` proves the exported description's range
obligations for every satisfying assignment. This is the single top-level claim.
Start with its [statement and proof](../starstream-interleaving-prover/lean/RangeObligations.lean).
Read the definitions of `Sat`, `Repairable` and `RangeObligations` in the pinned
Nightstream package (`frontend/lean/PGLApplication.lean`) to see exactly what
it promises. On the Rust side, review `batch::export_lean` and Nightstream's
`pgl_application::export_lean` to check that the generated `StarstreamCircuit.circuit`
faithfully describes the prover. Lean takes that generated description as input.

The top-level proof uses two family-specific theorems. `RangeRows.lean` supplies
shared proof lemmas.

- `SignerAddress.implied` proves the two signer-key addresses fit in 32 bits using the selector,
  the signer's 29-bit index decomposition and both exported address equations.
- `SavedPhase.repairable` proves the saved call-frame phase is repairable to four bits. An active save or
  restore copies a bounded phase. When the advice is out of range, the proof
  clears just that column and checks satisfaction, memory events, public inputs
  and both continuity endpoints.

To inspect the transitive axioms after building, run this in the Lean project:

```sh
printf '%s\n' 'import RangeObligations' '#print axioms StarstreamCircuit.rangeObligations' | lake env lean --stdin
```

The proof checks the inventory of column families. New obligations need proof
coverage. Each family proof also checks its exported name, column count and
width annotation so removing its obligation flags the stale proof. If constraints
move between exporter chunks, update the lookup hints in `SignerAddress.lean`
or `SavedPhase.lean`.

The [Quint–Lean trace experiment](../starstream-interleaving-prover/quint-lean/README.md)
checks segments of signer and effect-frame pop rows against the embedded
Quint actions. It constructs the abstract steps from a represented incoming
boundary and proves the outgoing boundary satisfies the same projection.

## Layout

The core specification is in the `spec/starstream.qnt` file.

[`src/events.rs`](src/events.rs) defines the outer event encoding for program trace commitments.

Transaction replay reconstructs a `TransactionStatement` from the trace.
`new_transaction` starts with the verifier's signer set and the owners of
input tokens in token ID order. The owners are present before any storage
loads, just as they are in the circuit's initial memory.

`set_storage` appends a UTXO and `preload_method` extends that input's ABI,
preserving order and duplicates even if execution later replaces the ABI.
`set_token_storage` records each token's storage and the owner it has at
that point, if any. The machine accepts a load without a preloaded owner,
as the circuit does, but such a run has no statement.
`begin_execution` records the script, arguments and resolved resource IDs.
It does not check that every preloaded token was loaded. The state keeps
the number of preloaded owners only for `transaction_complete`, which
requires as many loaded input tokens. The circuit has no such register,
because its verifier builds the initial owner memory from the statement.
It calls the entry script as a fresh coordinator, Coord(1), from the
transaction context, Coord(0). The entry coordinator's own `enter_call`
must match the call. The entry script may return any valid value.
Its return event commits to the value, which stays on the entry frame. Coord(0)
gets the turn and runs no code, so the transaction ignores the result. Output
processing can now begin. The phase stays `Running` until `finish_transaction`
sets `Finished`.
Finalization scans every UTXO in ID order (`get_storage` or `skip_consumed`). Each
`get_storage` is followed by `read_abi` for every final-generation registration,
in order, including duplicates, matching `OutputUtxo.methods`. These host-synthesized
reads are not program events. Next, `get_token_storage` scans all tokens in ID
order. Mint allocates IDs after the loaded tokens, and its exported entry establishes
the interface for attach and the storage getter. Each output binds the storage returned
by the token’s getter, its final owner from token owner memory, and its final trace root. Then `finalize_coordinator`
enumerates every allocated coordinator in ID order, starting at Coord(1), then
`finish_transaction` completes the transaction once the scan has reached the
allocator. Coord(0) owns no trace and is never finalized.
The circuit arithmetizes both the entry call and `call_coordinator`: each
targets the next coordinator from an allocator carried in the IVC state, and the
finalization scan reads every allocated coordinator's final trace root into the
transaction digest.

After finalization, `verify_transaction(expected)` checks `transaction_complete`
and compares `transaction_statement(state)` with the expected statement.
For example, a storage mismatch fails this final comparison. An out-of-order
`read_abi` still fails at that step against the current registrations.
Rust replay reports a failed final check as `QuintError::IncompleteExecution`.
Quint compares the records directly. The circuit commits to them and to
the instance trace roots, which are outside Quint's model.

Execution-only replay uses `new_tx` and `execution_complete`. It runs the
same machine with no preloaded owners and skips the statement comparison,
so its fixtures can load detached tokens.

The simulator in `spec/sim_core.qnt` samples an input plan and entry call
outside the machine state. It chooses output storage as each live UTXO is
visited and reads the current registrations in order.

`spec/sim.qnt` supplies its domain constants: simulation/REPL use up to two
inputs, four UTXOs/handles, three methods/values, initial ABIs of length 1–2,
and up to three registrations.

`npm run check` typechecks the specification and simulates it.

## Running

Install the repository-pinned Quint CLI and run the specification checks:

```sh
npm ci
npm run check
```

For model exploration, print one reproducible nondeterministic trace

```sh
npm run simulate
```

or open a REPL with the simulation module preloaded:

```sh
npm run repl
```

Inside the REPL, call `init`, concrete semantic actions, or the nondeterministic
`step`, and evaluate `state` to inspect the current model state.

Run the Quint-backed Rust tests:

```sh
npm ci
npm test
```

This also runs the differential trace tests against
`starstream-interleaving-prover`. These tests are ignored by default by
`cargo test` because they require Quint.

### Lean replay

[Starstream.lean](spec/Starstream.lean) defines the executable semantics.
[Replay.lean](spec/Replay.lean) reads the Serde representation of a Rust
`Trace` and an optional `TransactionStatement` from stdin. The Rust entry
point is `lean::replay(&trace, statement.as_ref())`. Passing `None` checks
execution only.

[tests/spec](tests/spec/) exercises the specification with handwritten Rust
traces, independently of the interleaver and circuit. [Tests.lean](spec/Tests.lean)
checks intermediate states, custom initial memory and values outside Rust's
types. Run both suites and the adapter tests without Quint from this directory.

```sh
(cd spec && lake build)
cargo test --no-default-features --features lean --test lean_replay --test spec -- --include-ignored
```

With both Lean and the pinned Quint CLI installed, `npm run test_compare`
builds the executable and runs the Rust spec and circuit conformance tests
with the `compare-specs` feature. Each call to `QuintVerifier::verify` or
`verify_transaction` must agree with Lean on acceptance, the index of the
first rejected step, or failure of the final check. The comparison covers
verdicts only. The Rust APIs for inspecting intermediate states still use
Quint's ITF output.
