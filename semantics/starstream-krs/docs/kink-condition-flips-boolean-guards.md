# KINK condition flips for Boolean parameters

The reproducer below uses the former Starstream source definition. [Archived verdicts](legacy-execution.lock)

The automatic condition-flip front end refuses a Boolean parameter used as both a function argument and its guard.
The refusal is `not-judged`, with detail that no node holding the edited occurrences appears once in the equation text.

## Reproduce

Use the focused corpus in [the definedness report](kink-condition-flips-definedness.md).
Run `krs kink coverage --corpus kink/.kink-flow/guard-refusal-focus --tier 2 --output json`.
In `families.flips.items`, find these two candidates.

| Candidate | Lowering |
| --- | --- |
| `flip--optional_unsigned_method_hashes_1+optional_unsigned_method_hashes_2--inspect` | `Inspect:Bool` appears in the argument list of `optionalUnsignedMethodHashes` and in both guards. |
| `flip--replay_continuation_1+replay_continuation_2--dropped` | `Dropped:Bool` appears in the argument list of `replayContinuation` and in both guards. |

For example, the two equations for `OptionalUnsignedMethodHashes` have complementary conditions.

```k
rule optionalUnsignedMethodHashes ( Inspect:Bool , Members:UnsignedAbiMembers )
  => unsignedMethodHashes ( Members:UnsignedAbiMembers )
  requires Inspect:Bool
rule optionalUnsignedMethodHashes ( Inspect:Bool , _:UnsignedAbiMembers )
  => .List
  requires notBool Inspect:Bool
```

## Requested behavior

Identify the edited occurrence by its position in the parsed guard or by the guard's source span.
In the example, swap the two Boolean guards and leave the left-hand sides intact.
A regression should show that the synthetic flip reaches the judge and that the text of the function arguments is preserved.
