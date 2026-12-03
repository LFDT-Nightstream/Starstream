# Batched upstream checker diagnostics

The upstream cases use exact source bytes from the single-file checker corpus.
KINK loads the canonical typechecker once for the batch and compares each source with the native checker.
For rejected inputs, the native adapter verifies the pinned diagnostic family and supplies the corresponding KRS refusal.
The required acceptance view compares the refusal and its reason as well as the acceptance decision.
The 49 inputs cover scalar checks, lexical binding, declaration registration, token prechecks, record construction and field access, scalar match diagnostics, disclosure requirements, public UTXO methods, and the scope of `resume`.
[Original inputs](../../FLOW.toml) · [Fixture selection and reason mapping](fixtures.ts) · [KINK flow](FLOW.toml)

From `semantics/starstream-krs`, with the native oracle built and `KRS` set, verify the generated manifest and replay the lock.

```sh
bun typecheck/kink/upstream/diagnostics/batched/generate.ts --check
"$KRS" kink emit --corpus typecheck/kink/upstream/diagnostics/batched
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/batched compare --locked
```

Run `bun typecheck/kink/upstream/diagnostics/batched/generate.ts` after editing the fixture selection.

## Disclosure requirements

The compiler reports E0045 for a private value used to initialize or assign to a public local and for a private value assigned to UTXO storage.
The comparison checks KRS's public-local or storage-specific refusal on the same source.

| Native `typecheck::tests` selector | KRS reason |
| --- | --- |
| `public_local_requires_public_initializer_error` | `public-binding-requires-disclosure` |
| `assignment_to_public_local_from_private_error` | `public-binding-requires-disclosure` |
| `storage_assignment_without_disclose_error` | `explicit-disclosure-required` |

The [checked facts corpus](../../checked-facts/README.md) checks resolved disclosure operations and storage access on accepted sources.

## Public UTXO methods

`utxo_public_method_argument_type_error` matches native E0031 to `call-argument-type` at a call to a concrete UTXO method.
`utxo_public_method_return_type_error` and `utxo_public_method_resume_return_type_error` match native E0009 to `return-mismatch`.
`utxo_public_method_yield_error` matches native E0051 to `yield-outside-constructor`.

The [public method syntax corpus](../../../../../syntax/kink/resource-declarations/public-methods/README.md) compares all twelve native public/private method fixtures, including the empty bodies in the argument-type, erased-handle, and member-name-conflict cases.
The four native E0002 name-conflict selectors compare a public method against another public method, a constructor, a private helper, and an ABI implementation member.
The pinned acceptance case `utxo_public_methods_are_contract_specific` gives two UTXOs a method with the same name.
The second acceptance case gives a single UTXO two implemented ABIs, each with a method named `value`, alongside the public method `reset`. [Distinct ABI scopes control](cases/distinct-abi-method-scopes.star)

If a UTXO has both a public-name collision and an unknown ABI in an implementation or yield, the native checker reports E0047 first. KRS reports the name collision first.
The erased-handle call reaches a generic `unknown-constructor` refusal. The native checker reports the E0021 receiver error.
The external private access case still needs a `CheckPart` rule for the private helper.

## Resume outside a UTXO method

The original helper function, test, and token mint cases report native E0061 and the KRS
`resume-outside-method` refusal. The original accepted case combines a public method,
an ABI method, and a private helper. It still needs the private helper body check.

## Remaining match cases from this batch

`match_tuple_of_bools_non_exhaustive` and `unreachable_pattern_error` stopped without a classified KRS refusal.
`non_exhaustive_match_error` included an indeterminate KRS path and could not be compared.
The native checker returned E0027, E0028, and E0027 respectively.
