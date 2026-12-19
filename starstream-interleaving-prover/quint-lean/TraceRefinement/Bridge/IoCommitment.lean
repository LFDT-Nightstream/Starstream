import TraceRefinement.Circuit.IoRows
import TraceRefinement.Bridge.EffectDictionary
import TraceRefinement.Bridge.Encoding
import TraceRefinement.Bridge.SignerBridge

/-! Sponge collision unrolling, record-framing injectivity, and the verifier's
transaction IO commitment (`transaction_commitment.rs`). -/

open StarstreamCircuit PGLApplication lean_bridge IoRows

namespace TraceRefinement

set_option maxRecDepth 8192

/-- The `(accumulator, block)` compression queries evaluated by `foldBlocks compress acc xs`. -/
def foldCalls (compress : Compress) (acc : Digest) : List Block → List (Digest × Block)
  | [] => []
  | b :: bs => (acc, b) :: foldCalls compress (compress acc b) bs

theorem foldCalls_append (compress : Compress) (acc : Digest) (xs ys : List Block) :
    foldCalls compress acc (xs ++ ys) =
      foldCalls compress acc xs ++ foldCalls compress (foldBlocks compress acc xs) ys := by
  induction xs generalizing acc with
  | nil => rfl
  | cons b bs ih =>
    simp only [List.cons_append, foldCalls, foldBlocks, List.foldl_cons, ih]

/-- A compression collision or zero-IV preimage among the queries actually evaluated when
folding `xs` and `ys` from `zeroDigest`. -/
def FoldBreak (compress : Compress) (xs ys : List Block) : Prop :=
  let xCalls := foldCalls compress zeroDigest xs
  let yCalls := foldCalls compress zeroDigest ys
  (∃ q₁ ∈ xCalls, ∃ q₂ ∈ yCalls, q₁ ≠ q₂ ∧ compress q₁.1 q₁.2 = compress q₂.1 q₂.2) ∨
  (∃ q ∈ xCalls ++ yCalls, compress q.1 q.2 = zeroDigest)

private theorem foldBreak_mono {compress : Compress} {xs' ys' : List Block} {x y : Block}
    (brk : FoldBreak compress xs' ys') : FoldBreak compress (xs' ++ [x]) (ys' ++ [y]) := by
  have subX : ∀ q ∈ foldCalls compress zeroDigest xs', q ∈ foldCalls compress zeroDigest (xs' ++ [x]) := by
    intro q hq; rw [foldCalls_append]; exact List.mem_append_left _ hq
  have subY : ∀ q ∈ foldCalls compress zeroDigest ys', q ∈ foldCalls compress zeroDigest (ys' ++ [y]) := by
    intro q hq; rw [foldCalls_append]; exact List.mem_append_left _ hq
  rcases brk with ⟨q₁, h₁, q₂, h₂, hne, heq⟩ | ⟨q, hq, hz⟩
  · exact .inl ⟨q₁, subX q₁ h₁, q₂, subY q₂ h₂, hne, heq⟩
  · refine .inr ⟨q, ?_, hz⟩
    rcases List.mem_append.mp hq with h₁ | h₂
    · exact List.mem_append_left _ (subX q h₁)
    · exact List.mem_append_right _ (subY q h₂)

/-- Equal folded digests imply identical block streams or an explicit hash break among the
evaluated compression queries. -/
theorem foldBlocks_eq_or_break {compress : Compress} {xs ys : List Block}
    (same : foldBlocks compress zeroDigest xs = foldBlocks compress zeroDigest ys) :
    xs = ys ∨ FoldBreak compress xs ys := by
  induction xs using List.reverseRecOn generalizing ys with
  | nil =>
    induction ys using List.reverseRecOn with
    | nil => exact .inl rfl
    | append_singleton ys' y _ =>
      have memY : (foldBlocks compress zeroDigest ys', y) ∈
          foldCalls compress zeroDigest (ys' ++ [y]) := by
        rw [foldCalls_append]; exact List.mem_append_right _ List.mem_cons_self
      simp only [foldBlocks, List.foldl_append, List.foldl_cons, List.foldl_nil] at same memY
      exact .inr (.inr ⟨(_, y), List.mem_append_right _ memY, same.symm⟩)
  | append_singleton xs' x ih =>
    induction ys using List.reverseRecOn with
    | nil =>
      have memX : (foldBlocks compress zeroDigest xs', x) ∈
          foldCalls compress zeroDigest (xs' ++ [x]) := by
        rw [foldCalls_append]; exact List.mem_append_right _ List.mem_cons_self
      simp only [foldBlocks, List.foldl_append, List.foldl_cons, List.foldl_nil] at same memX
      exact .inr (.inr ⟨(_, x), List.mem_append_left _ memX, same⟩)
    | append_singleton ys' y _ =>
      have memX : (foldBlocks compress zeroDigest xs', x) ∈
          foldCalls compress zeroDigest (xs' ++ [x]) := by
        rw [foldCalls_append]; exact List.mem_append_right _ List.mem_cons_self
      have memY : (foldBlocks compress zeroDigest ys', y) ∈
          foldCalls compress zeroDigest (ys' ++ [y]) := by
        rw [foldCalls_append]; exact List.mem_append_right _ List.mem_cons_self
      simp only [foldBlocks, List.foldl_append, List.foldl_cons, List.foldl_nil] at same memX memY
      open Classical in
      by_cases h : (xs'.foldl compress zeroDigest, x) = (ys'.foldl compress zeroDigest, y)
      · obtain ⟨hp, rfl⟩ := Prod.mk.inj h
        rcases ih hp with rfl | brk
        · exact .inl rfl
        · exact .inr (foldBreak_mono brk)
      · exact .inr (.inl ⟨(_, x), memX, (_, y), memY, h, same⟩)

/-- Left inverse to `IoRecord.blocks`: each tag fixes the exact block count and layout. -/
def decodeRecords : List Block → List IoRecord
  | [] => []
  | b₀ :: rest =>
    let tag := (b₀ 0).val
    if tag == Encoding.IoTag.Input then
      .input (b₀ 1) (fun i => b₀ ⟨2 + i.val, by omega⟩) :: decodeRecords rest
    else if tag == Encoding.IoTag.Consumed then
      .consumed (b₀ 1) (fun i => b₀ ⟨2 + i.val, by omega⟩) :: decodeRecords rest
    else if tag == Encoding.IoTag.Coordinator then
      .coordinator (b₀ 1) (fun i => b₀ ⟨2 + i.val, by omega⟩) :: decodeRecords rest
    else if tag == Encoding.IoTag.Finish then
      .finish :: decodeRecords rest
    else match rest with
    | [] => []
    | b₁ :: rest₁ =>
      if tag == Encoding.IoTag.InputMethod then
        .inputMethod (fun i => if _ : i.val < 7 then b₀ ⟨1 + i.val, by omega⟩ else b₁ 0) :: decodeRecords rest₁
      else if tag == Encoding.IoTag.OutputMethod then
        .outputMethod (fun i => if _ : i.val < 7 then b₀ ⟨1 + i.val, by omega⟩ else b₁ 0) :: decodeRecords rest₁
      else if tag == Encoding.IoTag.Output then
        .output (b₀ 1) (fun i => b₀ ⟨2 + i.val, by omega⟩)
          (fun i => if _ : i.val < 2 then b₀ ⟨6 + i.val, by omega⟩ else b₁ ⟨i.val - 2, by omega⟩) :: decodeRecords rest₁
      else if tag == Encoding.IoTag.OutputToken then
        .outputToken (b₀ 1) (b₀ 2) (fun i => b₀ ⟨3 + i.val, by omega⟩)
          (fun i => if _ : i.val = 0 then b₀ 7 else b₁ ⟨i.val - 1, by omega⟩) :: decodeRecords rest₁
      else match rest₁ with
      | [] => []
      | b₂ :: rest₂ =>
        .entry
          (fun i => if _ : i.val < 7 then b₀ ⟨1 + i.val, by omega⟩ else b₁ 0)
          (fun i => b₁ ⟨1 + i.val, by omega⟩)
          (fun i => if _ : i.val < 3 then b₁ ⟨5 + i.val, by omega⟩ else b₂ 0) :: decodeRecords rest₂

private theorem mkBlock_zero (w0 w1 w2 w3 w4 w5 w6 w7 : F) :
    mkBlock w0 w1 w2 w3 w4 w5 w6 w7 0 = w0 := rfl

private theorem tagVal (tag : Nat) (small : tag < ProtogaLattice.Params.v1Modulus) :
    (Fin.ofNat ProtogaLattice.Params.v1Modulus tag).val = tag :=
  Nat.mod_eq_of_lt small

private theorem decodeRecords_append (r : IoRecord) (rest : List Block) :
    decodeRecords (r.blocks ++ rest) = r :: decodeRecords rest := by
  have step (b : List Block) (h : r.blocks = b) :
      decodeRecords (b ++ rest) = r :: decodeRecords rest := by
    subst h
    cases r <;>
      (simp only [IoRecord.blocks, List.cons_append, List.nil_append]
       conv_lhs => unfold decodeRecords
       rw [mkBlock_zero, tagVal _ (by decide)]
       dsimp only [Encoding.IoTag.Input, Encoding.IoTag.InputMethod, Encoding.IoTag.Entry,
         Encoding.IoTag.Output, Encoding.IoTag.OutputMethod, Encoding.IoTag.Consumed,
         Encoding.IoTag.OutputToken, Encoding.IoTag.Coordinator, Encoding.IoTag.Finish]
       simp +decide only [↓reduceIte]) <;>
      (refine congrArg (· :: decodeRecords rest) ?_; congr 1 <;> (funext i; fin_cases i <;> rfl))
  exact step _ rfl

theorem decodeRecords_flatMap (rs : List IoRecord) :
    decodeRecords (rs.flatMap IoRecord.blocks) = rs := by
  induction rs with
  | nil => rfl
  | cons r tl ih =>
    rw [List.flatMap_cons, decodeRecords_append, ih]

theorem blocks_injective {rs₁ rs₂ : List IoRecord}
    (same : rs₁.flatMap IoRecord.blocks = rs₂.flatMap IoRecord.blocks) : rs₁ = rs₂ := by
  have h := congrArg decodeRecords same
  rwa [decodeRecords_flatMap, decodeRecords_flatMap] at h

theorem records_eq_or_break {compress : Compress} {rs₁ rs₂ : List IoRecord}
    (same : foldBlocks compress zeroDigest (rs₁.flatMap IoRecord.blocks) =
      foldBlocks compress zeroDigest (rs₂.flatMap IoRecord.blocks)) :
    rs₁ = rs₂ ∨ FoldBreak compress (rs₁.flatMap IoRecord.blocks) (rs₂.flatMap IoRecord.blocks) :=
  (foldBlocks_eq_or_break same).imp_left blocks_injective

/-! Verifier statement, finalized roots and IO commitment mirror (`transaction_commitment.rs`). -/

abbrev Value4 := Fin 4 → F

structure VerifierInputUtxo where
  storage : Value4
  methods : List EffectDictionary.MethodHash

structure VerifierInputToken where
  owner : UInt32
  storage : Value4

structure VerifierEntryCall where
  script : EffectDictionary.MethodHash
  arguments : Value4
  resourceIds : Fin 4 → UInt32

structure VerifierOutputUtxo where
  utxo : UInt32
  storage : Value4
  methods : List EffectDictionary.MethodHash

structure VerifierOutputToken where
  token : UInt32
  owner : UInt32
  storage : Value4

structure VerifierStatement where
  inputs : List VerifierInputUtxo
  inputTokens : List VerifierInputToken
  entry : VerifierEntryCall
  outputs : List VerifierOutputUtxo
  outputTokens : List VerifierOutputToken
  signers : List UInt64

/-- Finalized per-coroutine trace roots, indexed contiguously from `Utxo(0)`, `Token(0)` and `Coord(1)`. -/
structure VerifierRoots where
  utxos : List Digest
  tokens : List Digest
  coordinators : List Digest

/-- Side conditions checked by `transaction_commitment` and `check_token_records` in Rust. -/
structure ValidStatement (stmt : VerifierStatement) (roots : VerifierRoots) : Prop where
  -- Packed indices use 30 bits. Only coordinators start at one.
  utxoBound : roots.utxos.length ≤ 2^30
  tokenBound : stmt.outputTokens.length ≤ 2^30
  coordBound : roots.coordinators.length + 1 ≤ 2^30
  coordNonempty : 0 < roots.coordinators.length
  inputsLeUtxos : stmt.inputs.length ≤ roots.utxos.length
  inputTokensLeOutputs : stmt.inputTokens.length ≤ stmt.outputTokens.length
  tokenRootsLen : roots.tokens.length = stmt.outputTokens.length
  inputTokenOwners : ∀ tok ∈ stmt.inputTokens, tok.owner.toNat < stmt.inputs.length
  entryResources : ∀ j : Fin 4,
    let id := (stmt.entry.resourceIds j).toNat
    id = 0 ∨
      (∃ i < stmt.inputs.length, (id : Int) = coroutineCode (.Utxo i)) ∨
      (∃ i < stmt.inputTokens.length, (id : Int) = coroutineCode (.Token i))
  outputsSorted : stmt.outputs.Pairwise (fun a b => a.utxo.toNat < b.utxo.toNat)
  outputsBounded : ∀ out ∈ stmt.outputs, out.utxo.toNat < roots.utxos.length
  outputTokensIndexed : ∀ i (h : i < stmt.outputTokens.length),
    (stmt.outputTokens[i]'h).token.toNat = i
  outputTokenOwners : ∀ tok ∈ stmt.outputTokens, ∃ out ∈ stmt.outputs, out.utxo = tok.owner

def encodeMethodF (m : EffectDictionary.MethodHash) : Fin 8 → F :=
  fun i => Fin.ofNat _ (m i).toNat

def encodeEntryIdsF (ids : Fin 4 → UInt32) : Fin 4 → F :=
  fun i => Fin.ofNat _ (ids i).toNat

def packCidF (c : CoroutineId) : F :=
  Fin.ofNat _ (coroutineCode c).toNat

def inputUtxoRecords (inputs : List VerifierInputUtxo) : List IoRecord :=
  (List.range inputs.length).flatMap fun (i : Nat) =>
    match inputs[i]? with
    | some inp =>
      .input (packCidF (.Utxo (i : Int))) inp.storage :: inp.methods.map (fun m => .inputMethod (encodeMethodF m))
    | none => []

def inputTokenRecords (tokens : List VerifierInputToken) : List IoRecord :=
  (List.range tokens.length).filterMap fun (i : Nat) =>
    tokens[i]?.map fun tok => .input (packCidF (.Token (i : Int))) tok.storage

def utxoOutputRecords (outputs : List VerifierOutputUtxo) (utxoRoots : List Digest) : List IoRecord :=
  (List.range utxoRoots.length).flatMap fun (i : Nat) =>
    match utxoRoots[i]? with
    | some root =>
      match outputs.find? (fun o => o.utxo.toNat == i) with
      | some out =>
        .output (packCidF (.Utxo (i : Int))) out.storage root ::
          out.methods.map (fun m => .outputMethod (encodeMethodF m))
      | none => [.consumed (packCidF (.Utxo (i : Int))) root]
    | none => []

def tokenOutputRecords (outputs : List VerifierOutputToken) (tokenRoots : List Digest) : List IoRecord :=
  (List.range outputs.length).filterMap fun (i : Nat) =>
    match outputs[i]?, tokenRoots[i]? with
    | some out, some root =>
      some (.outputToken (packCidF (.Token (out.token.toNat : Int)))
        (packCidF (.Utxo (out.owner.toNat : Int))) out.storage root)
    | _, _ => none

def coordinatorRecords (coordRoots : List Digest) : List IoRecord :=
  (List.range coordRoots.length).filterMap fun (i : Nat) =>
    coordRoots[i]?.map fun root => .coordinator (packCidF (.Coord ((i : Int) + 1))) root

def statementRecords (stmt : VerifierStatement) (roots : VerifierRoots) : List IoRecord :=
  inputUtxoRecords stmt.inputs ++
  inputTokenRecords stmt.inputTokens ++
  [.entry (encodeMethodF stmt.entry.script) stmt.entry.arguments (encodeEntryIdsF stmt.entry.resourceIds)] ++
  utxoOutputRecords stmt.outputs roots.utxos ++
  tokenOutputRecords stmt.outputTokens roots.tokens ++
  coordinatorRecords roots.coordinators ++
  [.finish]

/-- Mirror of `transaction_commitment` in `src/transaction_commitment.rs`, parameterized over `compress`. -/
def transactionCommitment (compress : Compress) (stmt : VerifierStatement) (roots : VerifierRoots) : Digest :=
  foldBlocks compress zeroDigest ((statementRecords stmt roots).flatMap IoRecord.blocks)

/-- Explicit compression collision or zero-IV preimage among the Poseidon queries actually
evaluated when folding the circuit's emitted IO records and `transactionCommitment`. -/
def IoHashBreak (compress : Compress) (rows : List circuit.Assignment)
    (stmt : VerifierStatement) (roots : VerifierRoots) : Prop :=
  FoldBreak compress
    ((rows.filterMap rowIoRecord).flatMap IoRecord.blocks)
    ((statementRecords stmt roots).flatMap IoRecord.blocks)

def statementOwners (stmt : VerifierStatement) : List UInt32 :=
  stmt.inputTokens.map (·.owner)

def decodeValue (v : Value4) : List Int :=
  (List.range 4).map fun i =>
    if h : i < 4 then Operands.centered ((v ⟨i, h⟩).val : Int) else 0

/-- Project the verifier's statement into Quint's `TransactionStatement` representation. -/
def toQuintStatement (stmt : VerifierStatement) : TransactionStatement where
  inputs := stmt.inputs.map fun inp =>
    { storage := decodeValue inp.storage, methods := inp.methods.map EffectDictionary.decodeMethod }
  input_tokens := stmt.inputTokens.map fun tok =>
    { owner := (tok.owner.toNat : Int), storage := decodeValue tok.storage }
  entry :=
    { script := EffectDictionary.decodeMethod stmt.entry.script
      arguments := decodeValue stmt.entry.arguments
      resource_ids := (List.range 4).map fun i =>
        if h : i < 4 then ((stmt.entry.resourceIds ⟨i, h⟩).toNat : Int) else 0 }
  outputs := stmt.outputs.map fun out =>
    { utxo := (out.utxo.toNat : Int)
      storage := decodeValue out.storage
      methods := out.methods.map EffectDictionary.decodeMethod }
  output_tokens := stmt.outputTokens.map fun tok =>
    { token := (tok.token.toNat : Int)
      owner := (tok.owner.toNat : Int)
      storage := decodeValue tok.storage }
  signers := SignerBridge.signerSet stmt.signers

/-- Quint's `transaction_complete` check (`starstream.qnt`) holds at `s`. -/
def TransactionComplete (s : SpecState) : Prop :=
  BridgeStep (Quint.Set.ofList [.TransactionCompleteEvent]) s .take_transaction_complete
    { s with last_event := .TransactionCompleteEvent }

end TraceRefinement
