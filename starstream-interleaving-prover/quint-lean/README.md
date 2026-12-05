# Quint on the circuit's Lean 4.36 toolchain

This experiment checks segments containing signer checks and effect-frame pops
against the imported Quint actions and the Rust circuit export. Run it from the repository
root with Quint 0.35.0 on PATH:

```sh
starstream-interleaving-prover/quint-lean/check.sh
```

With npm, you can supply that CLI for just the command:

```sh
npm exec --yes --package=@informalsystems/quint@0.35.0 -- bash starstream-interleaving-prover/quint-lean/check.sh
```

The script fetches a pinned Quint checkout under `target/quint-lean-436/`,
applies the local Lean port, and builds the embedding. The four patches in
`port/` move Quint's toolchain and shared package revisions to the circuit's
versions and adapt Lean API calls in Veil, Lentil and lean-auto. The ordinary
circuit check regenerates the export, then the script compiles the Quint wrapper to
`signer.json` and rechecks the theorem against it.

## Reviewing in VS Code

After running the check once, open [TraceRefinement.lean](TraceRefinement.lean).
This directory is a Lake project using the circuit's Lean toolchain. The
editor reads the generated Quint module from `signer.json`, so it can show
the theorem and proof goals even when Quint is only installed through
`npm exec`. Rerun the check after editing the Quint sources or Rust circuit.
If the file was open during setup, run **Lean 4: Restart File**.

## What to review

Start with `traceRefinement` and its premise `RowView` in
[TraceRefinement.lean](TraceRefinement.lean). The theorem takes any contiguous
segment of an accepted run. For a supplied sequence of abstract states that
satisfies the row premises, it proves a path of Veil transitions in circuit
order, with the same endpoints. The segment may mix any number of signer
checks and effect-frame pops. The axiom check covers both branches.

The [Quint wrapper](signer.qnt) records the event in an auxiliary field on
each step. A signer row must produce `AssertSignedByEvent` with the exact key
assembled from that row. The next row can check a different key. A pop
records `PopEffectHandlerFrameEvent` and changes the underlying Starstream state.

- For signer checks, [SignerROM.initialReads](SignerROM.lean) derives the
  presence marker and key limbs from the accepted trace. The bridge proves
  membership in the transaction signer set for the modeled preload.
- For pops, [the depth proof](PopEffectHandlerFrame.lean) uses the exported R1CS equation and positive pre-depth
  to prove that the concrete post-depth is exactly one less over the integers.
  It uses that concrete post-depth in the abstract successor state.

One circuit assignment describes a transition. Its before and after columns
contribute to `stateIn` and `stateOut`. `ValidRun` equates the carried output
of each row with the carried input of the next. A Quint state can also depend
on data in memory, such as the contents of the call stack. To derive a Quint
step from circuit acceptance, both boundaries need a representation relating
the carried columns and memory to that abstract state.

The remaining decoding obligations are explicit in `RowView`. The caller
supplies the execution guards and the pop's live head, positive depth, and
pre-depth correspondence. The theorem assumes the signer-set correspondence
once at the start of the segment and carries it through both opcodes. The candidate
post-states also prescribe the framed fields and the popped head's parent.
Relating these fields to concrete memory and proving the views from circuit
acceptance are open. [`withSignerROM`](SignerBridge.lean) models the layout written by Rust's
[`preload_signers`](../src/memory.rs). Relating it to the verifier's
authenticated initial memory is also open.
