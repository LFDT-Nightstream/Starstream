import TraceRefinement.Spec.Eval
import TraceRefinement.Spec.Coordinator
import TraceRefinement.Spec.BeginExecution
import TraceRefinement.Spec.EnterCall

open Starstream

namespace TraceRefinement

theorem bind_some {α β : Type} {x : Option α} {k : α → Option β} {t : β} :
    (x >>= k) = some t ↔ ∃ a, x = some a ∧ k a = some t := Option.bind_eq_some_iff

theorem forwarded {s : SpecState} {args : ResourceArguments} {ids} :
    args.mapM (forward_resource s) = (some ids : Option (List (Option CoroutineId))) ↔
      (∀ a ∈ args, HeldArgument s a) ∧ args.map (forwardedId s) = ids := by
  induction args generalizing ids with
  | nil => simp
  | cons a tail ih =>
    have single (id) : forward_resource s a = some id ↔ HeldArgument s a ∧ forwardedId s a = id := by
      by_cases h : a.kind = 0
      · simp [forward_resource, h, HeldArgument, forwardedId]
      simp only [forward_resource, beq_iff_eq, h, ↓reduceIte]
      simp only [map_bind, guard_bind, pure_some]
      simp [HeldArgument, forwardedId, h, resolved, handleKey, and_assoc]
    simp only [List.mapM_cons, bind_some, single, ih, pure_some,
      List.map_cons, List.forall_mem_cons]
    simp [and_assoc]

theorem entryLoaded {ids : List Int} {s : SpecState} :
    ((ids.zip (ids.map decode_entry_resource)).all fun (word, id) =>
      match id with
      | some resource => is_loaded_input s resource
      | none => word == EMPTY_ENTRY_SLOT) = true ↔ ∀ id ∈ ids, loadedEntry s id := by
  induction ids with
  | nil => simp
  | cons a as ih =>
    simp only [List.map_cons, List.zip_cons_cons, List.all_cons, Bool.and_eq_true, ih, List.forall_mem_cons]
    apply and_congr_left
    intro _
    unfold loadedEntry
    cases decode_entry_resource a <;> simp

theorem typedEnter {s : SpecState} {args out}
    (types : ResourceTypes s) (success : bind_resources s args = some out) :
    TypedBindings s.token_type_ids s.enabled_methods out := by
  unfold bind_resources at success
  generalize args.zipIdx = pairs at success
  have typed := types.bindings
  generalize s.resource_resolver = m at typed success
  induction pairs generalizing m with
  | nil => cases success; exact typed
  | cons p ps ih =>
    obtain ⟨arg,i⟩ := p
    rw [List.foldlM_cons, bind_some] at success
    obtain ⟨next, h, tail⟩ := success
    refine ih (m := next) ?_ tail
    simp only [bind_some] at h
    obtain ⟨id, lookup, _, _, h⟩ := h
    cases id with
    | none => cases h; exact typed
    | some c =>
      simp only [bind_some, pure_some] at h
      obtain ⟨_, _, rfl⟩ := h
      exact typed.put (types.arguments c (List.mem_of_getElem? lookup)).1

end TraceRefinement
