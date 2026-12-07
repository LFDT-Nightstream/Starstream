# Quint on the circuit's Lean 4.36 toolchain

This experiment checks segments containing signer checks and effect-frame pops
against the imported Quint actions and the Rust circuit export. It uses the
Quint CLI pinned by the specification, so install that once and run the check
from the repository root:

```sh
npm ci --prefix starstream-interleaving-spec
starstream-interleaving-prover/quint-lean/check.sh
```

The script fetches a pinned Quint checkout, applies the local Lean port, and
builds the embedding. The four patches in `port/` move Quint's toolchain and
shared package revisions to the circuit's versions and adapt Lean API calls in
Veil, Lentil and lean-auto. The script fails when the three Lake manifests lock
a shared package to different revisions, so regenerate `port/quint.patch` after
a Nightstream bump changes them. The ordinary circuit check regenerates the
export, then the script compiles the Quint wrapper to `signer.json` and
rechecks the theorem against it.

The checkout and its packages are kept in `quint-lean` inside the shared git
directory, next to the circuit's `lake-packages`, so all worktrees reuse them.
Set `STARSTREAM_QUINT_LEAN` to keep them elsewhere.

## Reviewing in VS Code

After running the check once, open [TraceRefinement.lean](TraceRefinement.lean).
This directory is a Lake project using the circuit's Lean toolchain. The
editor reads the generated Quint module from `signer.json`, so it can show
the theorem and proof goals without Quint on PATH. Rerun the check after editing the Quint sources or Rust circuit.
If the file was open during setup, run **Lean 4: Restart File**.

## What to review

The public contracts are `Represents`, `traceRefinement`, and
`segmentRefinement` in [TraceRefinement.lean](TraceRefinement.lean).

- `traceRefinement` takes an accepted circuit run, an abstract starting state
  represented by its input columns and initial memory, and a signer preload
  predicate on that memory. If every row selects a signer check or an
  effect-frame pop, it constructs a sequence of Quint steps and proves that
  the final abstract state is represented by the output columns and final
  memory. The signer preload predicate also holds at the end.
- `segmentRefinement` applies the same theorem to a nonempty contiguous
  segment. Memory replay supplies its two memory boundaries. The prefix and
  suffix can contain arbitrary opcodes. The starting abstract state must
  represent the segment's entry boundary.
- `MatchingStep` checks the recorded event and the Veil transition of the
  [imported Quint actions](signer.qnt). A signer row records the exact
  `requestedSigner` from that row. The axiom check on `segmentRefinement`
  covers the whole-run theorem and both opcode proofs.

### Boundary representation

The Rust circuit exporter generates `StarstreamCircuit.Encoding` with the
phase codes, coroutine tags, and packing radix used by the prover.
`txPhaseCode`, `phaseCode`, and `coroutineCode` in
[TraceRefinement.lean](TraceRefinement.lean) match each Quint constructor
to its Rust encoding.

Both ends use the same carried-vector layout. `registers` locates each
position by its before-column in the exported continuity table. Lean checks
that reading the output vector at that position yields the corresponding
after-column. Consecutive rows share a boundary by `ValidRun` continuity.

The projection covers the transaction phase, current coroutine and its phase,
call-stack length, current effect head and local depth, and the effect arena
parent links used by pops. The representation requires an absent parent cell at
address zero and zero local effect depth for a token invocation. A populated parent cell identifies an in-bounds
abstract arena node with the same parent. The signer preload relates populated
signer slots to the starting signer set. The caller establishes these facts at
entry. The proof carries them through the supported steps.

Full stack-frame contents and additional transaction fields still participate
in the Quint semantics. Relating their concrete encodings to Quint and
establishing the entry conditions from a verifier-authenticated transaction
are separate work.

### Concrete proofs

[ExecutionRows.lean](ExecutionRows.lean) uses the exported one-hot and Boolean
constraints to determine all selectors from the active opcode. Substituting
them into exported rows yields the running phase, nonempty call stack, guest
phase condition, stable control registers and positive pop depth. Each such
row is written out with named columns and searched for in one export chunk;
the chunk number is the only layout hint.
[PopEffectHandlerFrame.lean](PopEffectHandlerFrame.lean) proves the outgoing
pop depth equals the incoming depth minus one over the integers.

[ReplayFrame.lean](ReplayFrame.lean) proves that replay leaves a memory
unchanged when no active port writes it, and that its reads then return the
initial contents. Both memory arguments below use it.
[BoundaryReplay.lean](BoundaryReplay.lean) splits replay at row boundaries.
It proves that both opcodes preserve the parent memory and that a pop reads
its outgoing head from the incoming head's parent cell.
[SignerROM.lean](SignerROM.lean) proves that the signer reads agree with the
initial ROMs and that both ROMs are preserved. [SignerBridge.lean](SignerBridge.lean)
checks the preload predicate for the slot layout used by Rust's
[`preload_signers`](../src/memory.rs).
