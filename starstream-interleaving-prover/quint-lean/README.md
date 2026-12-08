# Quint on the circuit's Lean 4.36 toolchain

This experiment checks segments containing signer checks, effect-scope updates, and handler dispatch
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
  predicate on that memory. If every row selects one of the seven supported
  opcodes, it constructs a sequence of Quint steps and proves that
  the final abstract state is represented by the output columns and final
  memory. The signer preload predicate also holds at the end.
- `segmentRefinement` applies the same theorem to a nonempty contiguous
  segment. Memory replay supplies its two memory boundaries. The prefix and
  suffix can contain arbitrary opcodes. The starting abstract state must
  represent the segment's entry boundary.
- `MatchingStep` checks the recorded event and the Veil transition of the
  [imported Quint actions](signer.qnt). Each row supplies its own operands to the imported action. The axiom check on `segmentRefinement` covers all seven opcode proofs and the whole-run theorem.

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

The representation relates the transaction phase, current coroutine and phase,
call-stack length, effect arena length, visible head and local depth. A populated
parent cell must name an allocated node and agree with its Quint parent. The
null parent cell at address zero must be absent. A token invocation has zero
local depth. Outside a pending search, the head must have enough ancestors to
account for every locally owned scope. During search, skipping a candidate
moves the head while preserving the raiser's depth.

The caller supplies the entry representation and signer preload. For effect
dispatch this includes an injective interpretation of method slots consistent
with method ROM, scope owner and frame ID cells, and registration bits. If the
segment starts during a pending search, its top effect frame must already agree
with the abstract effect identity and arguments. A raise inside the segment
establishes that condition from its own writes. Deriving these entry conditions
from a verifier-authenticated transaction remains separate work.

### What each opcode proves

| Opcode | Connection to the imported action |
| --- | --- |
| `AssertSignedBy` | The signer's two ROM limbs identify the requested member of the starting signer set. |
| `PushEffectHandlerFrame` | Arena length and depth increment over the integers. The new head stores the old head, current owner, and observed frame ID. |
| `AddEffectHandler` | Positive local depth identifies an allocated scope. Writing the registration bit inserts the corresponding dictionary identity in its effect set, including repeated insertion. |
| `PopEffectHandlerFrame` | The head moves to its stored parent, local depth decrements, and the arena retains the node. |
| `RaiseEffect` | The new top frame stores the method slot and eight argument limbs. The Quint state saves the raiser's context and enters the pending phase. |
| `SkipEffectHandler` | The top frame identifies the pending effect. A zero registration bit establishes absence at the candidate. Search advances to its parent. |
| `EnterEffectHandler` | The candidate registers the pending effect. Its owner and frame ID come from scope RAM, and all eight argument limbs agree with the pending frame. Entry installs the parent head and resets local depth. |

[ExecutionRows.lean](ExecutionRows.lean) derives selector, phase, register and
range facts from the exported R1CS rows. [EffectFrame.lean](EffectFrame.lean)
and [EffectMemory.lean](EffectMemory.lean) relate the active stack and scope
ports to replay. [DispatchContext.lean](DispatchContext.lean) carries the
dictionary, scope tables, and pending frame across boundaries.
[EffectOperands.lean](EffectOperands.lean) decodes Rust's hexadecimal effect
identities and four centered Goldilocks argument words.
[EffectActions.lean](EffectActions.lean) proves the corresponding Veil transitions.
