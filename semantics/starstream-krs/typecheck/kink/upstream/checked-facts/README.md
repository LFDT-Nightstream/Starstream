# Upstream checked facts for helpers and storage

This corpus preserves the original accepted source bytes from eighteen Rust typechecker cases.
The adapters read the checked artifacts and compare ordinary helper signatures and bodies.
The projection records scalar types, lexical binding sites and references, assignment targets, binary operand widths, nested helper calls and their results, Boolean conditions, and branch and loop body facts.
It represents integer literals by their resolved type, including signed minima and radix forms.
The disclosure and storage cases compare the explicit disclosure operations and their operand types, constructor parameter types, storage field types, and resolved storage reads and writes.
The original `return_on_every_path_in_tail` fixture compares explicit return literals through Boolean branches, an equality chain, scalar match arms, and a nested tail block.
Warning codes and public or private qualifiers remain separate observations.
The upstream inference traces record representation-specific compiler steps in separate snapshots. [Original source cases](../FLOW.toml) · [Peer flow](FLOW.toml)

The native oracle builds the compiler from the revision pinned in the migration manifest.
The build extracts a temporary source archive, retains the pinned dependency identities, and installs the corpus-local executable.
From the Starstream KRS workspace, with the pinned Cargo dependencies cached and `KRS` set:

```sh
bun typecheck/kink/upstream/checked-facts/build-native.ts
bun progress.ts run typecheck typecheck/kink/upstream/checked-facts compare --locked
```

The eighteen original Rust selectors passed on Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` with snapshot updates disabled.

## Remaining accepted source cases

The record and scalar match batch compares seven more accepted upstream cases. [Checked records and scalar matches](record-matches/README.md)
The public UTXO batch compares two cases with resolved constructor and method calls. [Checked public UTXO methods](public-utxo/README.md)
The constructor disclosure batch compares local bindings and storage writes in the two original private and public local fixtures. [Checked storage disclosure](storage-disclosure/README.md)
The event batch compares typed event declarations and resolved emission arguments. [Checked events](../checked-events/README.md)

The following accepted upstream cases require additional artifact observations.
The selector names below are qualified by `typecheck::tests::`.

| Required facts | Native selectors |
| --- | --- |
| Enum and built-in sum layouts, variant construction and bindings, and ordered match arms | `enum_match_inference`, `enum_struct_pattern_punning`, `exhaustive_match_all_variants`, `exhaustive_match_with_struct_payload`, `exhaustive_match_with_wildcard`, `let_else_pattern`, `match_arms_structural_enums_unify`, `option_explicit_annotation`, `option_none_constructor`, `option_pattern_matching`, `option_some_constructor`, `result_err_constructor`, `result_explicit_annotation`, `result_ok_constructor`, `result_pattern_matching` |
| Tuple type and member paths, product patterns, and branch-local bindings | `irrefutable_let_pattern`, `match_tuple_of_bools_exhaustive`, `match_unit_exhaustive`, `nested_tuple_pattern_binds_inner_types`, `tuple_expression_and_annotation` |
| ABI and host-call targets with argument types and narrowed receivers | `if_is_chain_different_abis`, `if_is_narrowing_with_method_call`, `namespace_import_runtime_call` |
| Explicit returns beside an effect handler | `return_on_every_path` |
| UTXO declaration and callable identities, resume, and concrete-to-root upcasts | `resume_inside_utxo_methods`, `utxo_upcast_to_root_utxo` |
| Token storage and declaration members, callback bindings, and operation target types | `token_attach_detach_call`, `token_valid` |
| Combined aggregate, ABI, call, match, and UTXO facts | `trailing_commas_everywhere` |

