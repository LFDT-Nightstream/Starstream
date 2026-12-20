import TraceRefinement.Circuit.TraceCommitmentMemory
import TraceRefinement.Bridge.IoCommitment

/-! Per-coroutine guest event projection, framing injectivity, and finalized trace root
correspondence (`commitment.rs` and `starstream_interleaving_spec::events`). -/

open StarstreamCircuit PGLApplication lean_bridge IoRows GuestEventRows TraceCommitmentMemory

namespace TraceRefinement

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

/-- Filter a single row for coroutine `c`'s guest event, if any. -/
def guestFilter (c : CoroutineId) (w : circuit.Assignment) : Option GuestEvent :=
  match rowGuestEntry w with
  | some (owner, ev) => if owner == coroutineCode c then some ev else none
  | none => none

/-- The guest event subtrace projected from `rows` for coroutine `c`, in execution order. -/
def coroutineEvents (rows : List circuit.Assignment) (c : CoroutineId) : List GuestEvent :=
  rows.filterMap (guestFilter c)

/-- The 8-field blocks of a guest event stream. -/
def guestEventBlocks (es : List GuestEvent) : List Block :=
  es.flatMap GuestEvent.blocks

/-- Folded commitment of a guest event stream from `zeroDigest`. -/
def guestCommitment (compress : Compress) (es : List GuestEvent) : Digest :=
  foldBlocks compress zeroDigest (guestEventBlocks es)

/-- The 8-field blocks committed by coroutine `c` across `rows`. -/
def coroutineBlocks (rows : List circuit.Assignment) (c : CoroutineId) : List Block :=
  guestEventBlocks (coroutineEvents rows c)

/-- Folded commitment of coroutine `c`'s guest event subtrace from `zeroDigest`. -/
def coroutineCommitment (compress : Compress) (rows : List circuit.Assignment)
    (c : CoroutineId) : Digest :=
  guestCommitment compress (coroutineEvents rows c)

/-- Every finalized per-coroutine root supplied to the transaction verifier equals the
folded commitment of that coroutine's guest event subtrace in `rows`. -/
structure RootsMatch (compress : Compress) (rows : List circuit.Assignment)
    (roots : VerifierRoots) : Prop where
  utxos : ∀ i (h : i < roots.utxos.length),
    roots.utxos[i]'h = coroutineCommitment compress rows (.Utxo (i : Int))
  tokens : ∀ k (h : k < roots.tokens.length),
    roots.tokens[k]'h = coroutineCommitment compress rows (.Token (k : Int))
  coordinators : ∀ j (h : j < roots.coordinators.length),
    roots.coordinators[j]'h = coroutineCommitment compress rows (.Coord ((j : Int) + 1))

/-- The verifier supplies one root per allocated coroutine, including consumed UTXOs.
Coordinator IDs start at one because the transaction context has no guest trace. -/
structure RootsComplete (roots : VerifierRoots) (t : SpecState) : Prop where
  utxos : (roots.utxos.length : Int) = t.state.next_utxo_id
  tokens : (roots.tokens.length : Int) = t.state.next_token_id
  coordinators : (roots.coordinators.length : Int) + 1 = t.state.next_coordinator_id

/-- Left inverse to `GuestEvent.blocks`: each discriminant tag `1..27` fixes the exact
block count and word layout. -/
def decodeGuestEvents : List Block → List GuestEvent
  | [] => []
  | b₀ :: rest =>
    let tag := (b₀ 0).val
    if tag == Encoding.EventTag.YieldBegin then
      .yieldBegin :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.Return then
      .returnCall (fun i => b₀ ⟨1 + i.val, by omega⟩) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.SetStorage then
      .setStorage (fun i => b₀ ⟨1 + i.val, by omega⟩) (b₀ 5) (b₀ 6) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.GetStorage then
      .getStorage (fun i => b₀ ⟨1 + i.val, by omega⟩) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.ExitEffectHandler then
      .exitEffectHandler (fun i => b₀ ⟨1 + i.val, by omega⟩) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.ResumeEffect then
      .resumeEffect (fun i => b₀ ⟨1 + i.val, by omega⟩) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.ReceiveNewResourceHandle then
      .receiveNewResourceHandle (b₀ 1) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.ReceiveCallResult then
      .receiveCallResult (fun i => b₀ ⟨1 + i.val, by omega⟩) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.PushEffectHandlerFrame then
      .pushEffectHandlerFrame (b₀ 1) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.PopEffectHandlerFrame then
      .popEffectHandlerFrame :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.AssertSignedBy then
      .assertSignedBy (b₀ 1) (b₀ 2) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.Attach then
      .attach (b₀ 1) (b₀ 2) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.EnterAttach then
      .enterAttach (b₀ 1) (b₀ 2) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.Upcast then
      .upcast (b₀ 1) (b₀ 2) :: decodeGuestEvents rest
    else if tag == Encoding.EventTag.GetTokenStorage then
      .getTokenStorage (fun i => b₀ ⟨1 + i.val, by omega⟩) (b₀ 5) :: decodeGuestEvents rest
    else match rest with
    | [] => []
    | b₁ :: rest₁ =>
      let m7 : Fin 8 → F := fun i => if _ : i.val < 7 then b₀ ⟨1 + i.val, by omega⟩ else b₁ 0
      let m6 : Fin 8 → F := fun i =>
        if _ : i.val < 6 then b₀ ⟨2 + i.val, by omega⟩ else b₁ ⟨i.val - 6, by omega⟩
      let a1 : Fin 4 → F := fun i => b₁ ⟨1 + i.val, by omega⟩
      let a2 : Fin 4 → F := fun i => b₁ ⟨2 + i.val, by omega⟩
      if tag == Encoding.EventTag.NewUtxo then
        .newUtxo m7 a1 :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.EnterConstructor then
        .enterConstructor m7 a1 :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.RegisterMethod then
        .registerMethod m7 :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.CallMethod then
        .callMethod (b₀ 1) m6 a2 :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.RaiseEffect then
        .raiseEffect m7 a1 :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.EnterEffectHandler then
        .enterEffectHandler (b₀ 1) m6 a2 :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.AddEffectHandler then
        .addEffectHandler m7 :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.Mint then
        .mint m7 a1 :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.EnterMint then
        .enterMint m7 a1 (b₁ 5) :: decodeGuestEvents rest₁
      else if tag == Encoding.EventTag.HasMethod then
        .hasMethod (b₀ 1) m6 (b₁ 2) :: decodeGuestEvents rest₁
      else match rest₁ with
      | [] => []
      | b₂ :: rest₂ =>
        let h4 : Fin 4 → F := fun i =>
          if _ : i.val < 2 then b₁ ⟨6 + i.val, by omega⟩ else b₂ ⟨i.val - 2, by omega⟩
        if tag == Encoding.EventTag.EnterCall then
          .enterCall m7 a1 (b₁ 5) h4 :: decodeGuestEvents rest₂
        else
          .callCoordinator m7 a1 (b₁ 5) h4 :: decodeGuestEvents rest₂

private theorem mkBlock_zero (w0 w1 w2 w3 w4 w5 w6 w7 : F) :
    mkBlock w0 w1 w2 w3 w4 w5 w6 w7 0 = w0 := rfl

private theorem tagVal (tag : Nat) (small : tag < ProtogaLattice.Params.v1Modulus) :
    (Fin.ofNat ProtogaLattice.Params.v1Modulus tag).val = tag :=
  Nat.mod_eq_of_lt small

private theorem decodeGuestEvents_append (ev : GuestEvent) (rest : List Block) :
    decodeGuestEvents (ev.blocks ++ rest) = ev :: decodeGuestEvents rest := by
  have step (b : List Block) (h : ev.blocks = b) :
      decodeGuestEvents (b ++ rest) = ev :: decodeGuestEvents rest := by
    subst h
    cases ev <;>
      (simp only [GuestEvent.blocks, List.cons_append, List.nil_append]
       conv_lhs => unfold decodeGuestEvents
       rw [mkBlock_zero, tagVal _ (by decide)]
       dsimp only [Encoding.EventTag.NewUtxo, Encoding.EventTag.EnterConstructor,
         Encoding.EventTag.YieldBegin, Encoding.EventTag.RegisterMethod,
         Encoding.EventTag.Return, Encoding.EventTag.CallMethod,
         Encoding.EventTag.EnterCall, Encoding.EventTag.SetStorage,
         Encoding.EventTag.GetStorage, Encoding.EventTag.RaiseEffect,
         Encoding.EventTag.EnterEffectHandler, Encoding.EventTag.ExitEffectHandler,
         Encoding.EventTag.ResumeEffect, Encoding.EventTag.ReceiveNewResourceHandle,
         Encoding.EventTag.ReceiveCallResult, Encoding.EventTag.PushEffectHandlerFrame,
         Encoding.EventTag.AddEffectHandler, Encoding.EventTag.PopEffectHandlerFrame,
         Encoding.EventTag.CallCoordinator, Encoding.EventTag.AssertSignedBy,
         Encoding.EventTag.Attach, Encoding.EventTag.EnterAttach,
         Encoding.EventTag.Upcast, Encoding.EventTag.GetTokenStorage,
         Encoding.EventTag.Mint, Encoding.EventTag.EnterMint,
         Encoding.EventTag.HasMethod]
       simp +decide only [↓reduceIte]) <;>
      (refine congrArg (· :: decodeGuestEvents rest) ?_;
       first | rfl | (congr 1 <;> (funext i; fin_cases i <;> rfl)))
  exact step _ rfl

theorem decodeGuestEvents_flatMap (es : List GuestEvent) :
    decodeGuestEvents (es.flatMap GuestEvent.blocks) = es := by
  induction es with
  | nil => rfl
  | cons ev tl ih =>
    rw [List.flatMap_cons, decodeGuestEvents_append, ih]

theorem guestBlocks_injective {es₁ es₂ : List GuestEvent}
    (same : es₁.flatMap GuestEvent.blocks = es₂.flatMap GuestEvent.blocks) : es₁ = es₂ := by
  have h := congrArg decodeGuestEvents same
  rwa [decodeGuestEvents_flatMap, decodeGuestEvents_flatMap] at h

theorem guestEvents_eq_or_break {compress : Compress} {es₁ es₂ : List GuestEvent}
    (same : foldBlocks compress zeroDigest (es₁.flatMap GuestEvent.blocks) =
      foldBlocks compress zeroDigest (es₂.flatMap GuestEvent.blocks)) :
    es₁ = es₂ ∨ FoldBreak compress (es₁.flatMap GuestEvent.blocks) (es₂.flatMap GuestEvent.blocks) :=
  (foldBlocks_eq_or_break same).imp_left guestBlocks_injective

end TraceRefinement
