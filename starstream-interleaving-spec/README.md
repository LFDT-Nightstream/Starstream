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

Transaction replay uses `new_transaction` / `verify_transaction`: load storage and
ABIs, then `begin_execution` closes loading by calling the entry script. This step
is host-synthesized, like `preload_method`: the transaction context, Coord(0), calls
a fresh coordinator (always Coord(1)) with the script identity and argument root of
the statement's entry call, and the entry coordinator's own `enter_call` event must
match them. The entry script is therefore entered exactly like an imported one, and
a transaction commits to what it ran. The entry script may return any valid value.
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
Execution-only tests can still use `new_tx` / `verify`; they also open with
`begin_execution`, with no statement to check the entry call against.

The shared `spec/sim_core.qnt` loads sampled inputs, explores execution, then
synthesizes matching outputs once, tracked by a simulator-only `outputs_installed`
flag without changing the core phase. Fixed-statement rejection
tests run against the core spec, not this output-synthesis wrapper.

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
