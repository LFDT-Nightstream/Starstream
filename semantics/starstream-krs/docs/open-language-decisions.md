# Language decisions for the next Starstream semantics review

## Which expressions can be called?

The written source rule requires a function name as the callee and puts callee evaluation before arguments.
The pinned native checker accepts some function-valued blocks and conditionals.
When their paths share one declaration, native lowering can jump directly to it and skip the head's computation.
The checked corpus has 20 required agreeing cases and two report-only admission differences. [Source rule](../../../docs/language-spec.md#expressions) · [Pinned callable probes and KINK evidence](../typecheck/kink/postfix-calls/README.md)

Assume `inc(3)` returns `4` and `choose()` traps.

| Call head | Native at `583a8b25` | If immediate computed calls evaluate their heads |
| --- | --- | --- |
| `(inc)(3)` | Returns `4` | Returns `4` |
| `({ inc })(3)` | Returns `4` | Returns `4` |
| `({ error; inc })(3)` | Returns `4` | Traps before evaluating arguments |
| `({ return 9; inc })(3)` in a script returning `i64` | Returns `4` | Returns `9` from the script before evaluating arguments |
| `(if (choose()) { inc } else { inc })(3)` | Returns `4` | Traps before evaluating arguments |

The completion-target locked comparison confirms the grouped-name control and all four native results.
KRS reports an unsupported body form for each of the four computed heads. [Computed call head probes](../interpret/kink/computed-call-head-decision/README.md)

The immediate choice is whether those computed forms belong in the language.
I recommend keeping direct call heads for now, including grouped names and the existing resolved constructor and method paths.
If that is the intended language rule, give the extra native admissions an explicit disposition with pinned native acceptance and an independent KRS rejection witness.
If computed heads are intended, begin with immediate calls whose normally completing paths select one statically known helper.
Preserve head computation and abrupt control before evaluating arguments, keep the callable signature and declaration identity distinct, and capture the disagreement with the current native lowering.
First-class storage of callable values, distinct branches selecting different targets, and computed method receivers need their own rules. [Checker and guest handoff](../typecheck/kink/postfix-calls/README.md#computed-head-admission-decision)

## Which handler state survives a UTXO yield?

Ordinary lexical lookup and assignment support a shared mutable place while the enclosing activation is live.
Existing cases distinguish reading after a subject mutation, writing through a handler and reading from the continuation, and forwarding the same place to a nested handler.
Their expected values follow from the lexical rules. The pinned native compiler accepts these sources but cannot lower the enclosing reads or writes.
That is enough to start an independently checked model for live activations and to retain the native limitation as observed evidence. [Source scoping rules](../../../docs/language-spec.md#scopes) · [Capture cases](../typecheck/kink/upstream/diagnostics/handler-capture/README.md) · [Pinned nested capture lowering](../interpret/kink/source-handler-capture/nested-formal/README.md)

A UTXO yield adds a lifetime question.
In the scoped probes, a plain constructor yield completed on both sides. Capture-free constructor handlers passed both checkers but failed native lowering and stopped KRS before guest execution.
Before specifying persisted mutable places, decide whether a handler scope may stay active across a constructor yield and what must be restored on resumption or hydration.
First establish the behavior with a capture-free case. [KRS lowering and yield traversal](../interpret/src/lower.rs)

## What facts survive a UTXO resource transition?

The narrowed-receiver corpus establishes a lexical call-site check. The documented coroutine resumes until another yield or completion.
The frozen native checker accepts the exact case where a public method resumes a constructor that completes and the caller uses the same binding again.
KRS rejects that case with `consumed-resource-reuse`. Its independent pattern checks the rejection and the absence of a published checked graph. The focused mutation loses the continuation fact and admits the case.
The two checkers agree on nine controls, including a method that only writes storage, a constructor that yields again, and a separate allocation of the same declared resource.
Decide whether provable same-binding consumption must fail during static checking. The current model follows the specification's assignment of handle tracking to caller flow typing.
Alias validity after re-yield and the facts required at a branch join remain separate decisions. [Coroutine lifetime rules](../../../docs/language-spec.md#utxo-methods-and-coroutine-lifetimes) · [Same-binding evidence](../typecheck/kink/definite-resource-reuse/README.md) · [Narrowed ABI use evidence](../typecheck/kink/upstream/diagnostics/abi-values/usage-policy/README.md)

## Which line breaks end a line comment?

For a source beginning with `// Regular comment` followed by a separator and then `contract;\ncontract;\n`, both parsers expose two declarations with LF as the separator.
With CR or U+2028, the frozen native parser includes the first declaration in the comment and exposes one declaration. The default KRS scanner exposes two.
The native isolated comment parser requires LF, and the production comment collector also accepts EOF.
Decide which Unicode line breaks end a source comment and how an EOF-terminated comment participates in whole-file admission.
The two original LF prefix assertions depend on scanner layout provenance. Their expected prefixes and byte ranges are known independently of this decision. [Scanner layout observations](krs-typed-source-origins.md#scanner-layout-occurrences)

## Can a fully enumerated integer match omit a wildcard?

The frozen checker treats integers as an open exhaustiveness domain.
An authored `u8` match with one arm for each of the 256 values is rejected with E0027.
The language specification describes exhaustiveness in terms of all possible cases. [Match expressions](../../../docs/language-spec.md#expressions)

Decide whether the language promises to accept full enumeration of a bounded integer or requires an arm that covers arbitrary integers.
The completion-pin comparison follows the frozen checker and retains the full `u8` case so a future policy change has a direct regression test.

## Where should checked parameter visibility be published?

Frozen native Typed AST records visibility for each formal.
The four written `pub` formals in the original Score and hash-preimage programs govern storage writes inside their checked bodies.
The KRS checker uses that visibility while binding the formal, then publishes its name, slot, and type for execution.
An ordinary public and private argument read therefore have the same execution representation. [Parameter checking](../typecheck/src/parameters.rs) · [Checked argument publication](../typecheck/src/artifact.rs)

The written modifier and effective visibility differ.
`Score::Finish(total)` has no written modifier and native marks its event argument public.
The `Score` ABI method declarations carry private formals while the corresponding public implementation formals permit the checked storage writes.
The exact policy controls exercise the two original sources, the four independent modifier removals, and recovery with explicit disclosure. [Existing formal visibility comparison](../typecheck/kink/upstream/diagnostics/public-disclosure-order/formal-parameters/README.md)

Decide whether downstream checking or proofs need a published formal visibility fact.
If they do, a checker-owned observation can retain the effective flag by resolved module, declaration identity, and formal slot, with a separate source projection for the written modifier.
The original behavior comparison can proceed with the current checked execution representation.

## Checkpoint and merge order

1. Checkpoint the verified corpus, projections, and native defect dispositions in reviewable groups. Keep each group's semantic edits with their dependent fixtures and locked evidence.
2. Continue independent source-location and live-handler work. Keep static resource alias flow separate from direct-call admission. Audit selectors, coverage gaps, and surviving mutants by their owning definition while those changes are in flight.
3. Review the computed-call policy in a focused PR based on the checkpoint. Include the written rule, immediate checker and guest consequences, and precise dispositions for any intentional native differences.
4. Join dependent work, refresh affected evidence, and run the final scoped campaign. The strict gate also requires the target-pin inventory and the applicable native release proof receipts. [Work order](progress.html#work-order) · [Release proof assertion audit](proof-assertion-audit.md)
