import TraceRefinement.Statement

open StarstreamCircuit Starstream

namespace TraceRefinement.Proof

/-- Selecting a guest entry by its packed owner agrees with selecting the
specification event by coroutine ID. -/
private theorem ownedCons {w s e t} (agreement : GuestAgreement w s e t)
    (rows : List circuit.Assignment) (c : CoroutineId) :
    (coroutineEvents (w :: rows) c).map (·.toEvent) =
      let tail := (coroutineEvents rows c).map (·.toEvent)
      if event_owner s t e = some c then e :: tail else tail := by
  unfold GuestAgreement at agreement
  unfold coroutineEvents
  rw [List.filterMap_cons]
  generalize rows.filterMap (guestFilter c) = rest
  unfold guestFilter
  generalize GuestEventRows.rowGuestEntry w = entry at agreement ⊢
  generalize event_owner s t e = owner at agreement ⊢
  cases entry with
  | none =>
    cases owner <;> simp_all
  | some pair =>
    obtain ⟨id, guest⟩ := pair
    cases owner with
    | none => simp at agreement
    | some other =>
      simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at agreement
      obtain ⟨rfl, rfl⟩ := agreement
      by_cases same : other = c
      · subst other; simp
      · have distinct : coroutineCode other ≠ coroutineCode c := fun h => same (coroutineCode_injective h)
        simp [same, distinct]

/-- Padding has no guest entries, so filtering it out for replay preserves every
per-coroutine commitment stream. -/
private theorem withoutPadding {rows : List circuit.Assignment}
    (sat : ∀ w ∈ rows, circuit.Sat w) (c : CoroutineId) :
    coroutineEvents (eventRows rows) c = coroutineEvents rows c := by
  unfold coroutineEvents eventRows
  induction rows with
  | nil => rfl
  | cons w ws ih =>
    have tail := ih (fun x hx => sat x (List.mem_cons_of_mem _ hx))
    obtain ⟨col, _, sel⟩ := ExecutionRows.oneHot (sat w List.mem_cons_self)
    have bit := sel ExecutionRows.paddingSelector (by decide)
    by_cases pad : col = ExecutionRows.paddingSelector
    · subst col
      have empty : guestFilter c w = none := by
        unfold guestFilter
        rw [GuestEventRows.rowGuestEntry_padding sel]
      simp [bit, empty, tail]
    · have off : circuit.env w ExecutionRows.paddingSelector = 0 :=
        bit.trans (ite_eq_right (Ne.symm pad))
      simp [off, List.filterMap_cons, tail]

/-- Extract one event per row. The starting index affects only rejected replays. -/
private theorem replayOfSteps {s t : SpecState} {rows : List circuit.Assignment}
    (steps : Steps MatchingStep s rows t) :
    ∃ events, List.Forall₂ MatchesEvent rows events ∧
      (∀ i, replay_from s i events = .ok t) ∧
      ∀ c, owned_events s events c = some ((coroutineEvents rows c).map (·.toEvent)) := by
  induction steps with
  | nil => exact ⟨[], .nil, fun _ => rfl, fun _ => rfl⟩
  | cons matched _ ih =>
    obtain ⟨event, matchesRow, accepted, agreement⟩ := matched
    obtain ⟨events, matchesTail, replayed, owned⟩ := ih
    refine ⟨event :: events, .cons matchesRow matchesTail, fun i => ?_, fun c => ?_⟩
    · simp only [replay_from, accepted, replayed]
    · rw [ownedCons agreement]
      simp [owned_events, accepted, owned]

private theorem initialOfStatement (stmt : VerifierStatement) :
    new_transaction ((toSpecStatement stmt).input_tokens.map (·.owner))
      (toSpecStatement stmt).signers =
    initialTransaction (statementOwners stmt) stmt.signers := by
  simp [initialTransaction, statementOwners, toSpecStatement, Function.comp_def]

theorem verifyTraceOfSteps {stmt : VerifierStatement} {t : SpecState}
    {rows : List circuit.Assignment}
    (sat : ∀ w ∈ rows, circuit.Sat w)
    (steps : Steps MatchingStep
      (initialTransaction (statementOwners stmt) stmt.signers) (eventRows rows) t)
    (observed : transaction_statement t = some (toSpecStatement stmt))
    (complete : TransactionComplete t) :
    ∃ events, List.Forall₂ MatchesEvent (eventRows rows) events ∧
      verify_trace (toSpecStatement stmt) events = true ∧
      ∀ c, owned_events (initialTransaction (statementOwners stmt) stmt.signers) events c =
        some ((coroutineEvents rows c).map (·.toEvent)) := by
  obtain ⟨events, matched, replayed, owned⟩ := replayOfSteps steps
  refine ⟨events, matched, ?_, fun c => by rw [owned, withoutPadding sat]⟩
  unfold TransactionComplete at complete
  simp [verify_trace, verify, initialOfStatement, replayed, verify_transaction, complete, observed]

end TraceRefinement.Proof
