import TraceRefinement.Proof.TransactionIds

open StarstreamCircuit Starstream
open CircuitRow (column word)

namespace TraceRefinement.Proof

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

theorem guestAgreement {op w m f s t} (sel : ExecutionRows.Selected op w)
    (sat : circuit.Sat w)
    (before : Represents (registers (circuit.stateIn w)) m s)
    (after : Represents (registers (circuit.stateOut w)) f t) :
    GuestAgreement w s (rowEvent w op) t := by
  unfold GuestAgreement
  rw [GuestEventRows.rowGuestEntry_selected sel]
  have curr : word w (column "COL_CURR_BEFORE") = coroutineCode s.curr := before.curr
  have next : word w (column "COL_CURR_AFTER") = coroutineCode t.curr := after.curr
  have utxo : word w (column "COL_NEXT_UTXO_ID_BEFORE") = s.next_utxo_id := before.nextUtxo
  have token : word w (column "COL_NEXT_TOKEN_ID_BEFORE") = s.next_token_id := before.tokens.allocator
  have cursor : word w OutputRows.cursor = s.output_cursor := before.output.1
  suffices owner : (opGuestEvent w op).map (fun _ => opEventOwner w op) =
      (event_owner s t (rowEvent w op)).map coroutineCode by
    have tagged := congrArg (Option.map fun id => (id, rowEvent w op)) owner
    simp only [Option.map_map, Function.comp_def] at tagged ⊢
    rw [← tagged]
    cases op <;> rfl
  cases op
  case setStorage =>
    rcases StorageRows.kind sel sat with ⟨u, off⟩ | ⟨_, on⟩
    · rw [show rowEvent w .setStorage = .SetStorage (Operands.arguments w) from ite_eq_left off]
      apply congrArg some
      exact (utxoLoadBoundary sel sat u).trans (congrArg (fun i => 4 * i + 1) utxo)
    · have ne : circuit.env w StorageRows.token ≠ 0 := by rw [on]; decide
      rw [show rowEvent w .setStorage = .SetTokenStorage (Operands.arguments w)
        (word w ResourceRows.tokenTypeId) from ite_eq_right ne]
      apply congrArg some
      exact (tokenLoadBoundary sel sat on).trans (congrArg (fun i => 4 * i + 2) token)
  case getStorage =>
    exact congrArg some ((utxoOutputBoundary (by decide) sel sat).trans
      (congrArg (fun i => 4 * i + 1) cursor))
  case getTokenStorage =>
    have eq := tokenOutputBoundary sel sat
    rw [cursor, utxo] at eq
    exact congrArg some eq

  all_goals first | rfl | exact congrArg some curr | exact congrArg some next

end TraceRefinement.Proof
