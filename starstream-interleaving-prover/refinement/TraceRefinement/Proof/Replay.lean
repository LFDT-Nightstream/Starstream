import TraceRefinement.Statement

open StarstreamCircuit Starstream

namespace TraceRefinement.Proof

/-- Extract one event per row. The starting index affects only rejected replays. -/
private theorem replayOfSteps {s t : SpecState} {rows : List circuit.Assignment}
    (steps : Steps MatchingStep s rows t) :
    ∃ events, List.Forall₂ MatchesEvent rows events ∧
      ∀ i, replay_from s i events = .ok t := by
  induction steps with
  | nil => exact ⟨[], .nil, fun _ => rfl⟩
  | cons matched _ ih =>
    obtain ⟨event, matchesRow, accepted, _⟩ := matched
    obtain ⟨events, matchesTail, replayed⟩ := ih
    refine ⟨event :: events, .cons matchesRow matchesTail, fun i => ?_⟩
    simp only [replay_from, accepted, replayed]

private theorem initialOfStatement (stmt : VerifierStatement) :
    new_transaction ((toSpecStatement stmt).input_tokens.map (·.owner))
      (toSpecStatement stmt).signers =
    initialTransaction (statementOwners stmt) stmt.signers := by
  simp [initialTransaction, statementOwners, toSpecStatement, Function.comp_def]

theorem verifyTraceOfSteps {stmt : VerifierStatement} {t : SpecState}
    {rows : List circuit.Assignment}
    (steps : Steps MatchingStep
      (initialTransaction (statementOwners stmt) stmt.signers) rows t)
    (observed : transaction_statement t = some (toSpecStatement stmt))
    (complete : TransactionComplete t) :
    ∃ events, List.Forall₂ MatchesEvent rows events ∧
      verify_trace (toSpecStatement stmt) events = true := by
  obtain ⟨events, matched, replayed⟩ := replayOfSteps steps
  refine ⟨events, matched, ?_⟩
  unfold TransactionComplete at complete
  simp [verify_trace, verify, initialOfStatement, replayed, verify_transaction, complete, observed]

end TraceRefinement.Proof
