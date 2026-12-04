# Postfix call checking

Both observers receive the same Starstream source bytes and companion files.
The native observer stages the same workspace and calls the pinned compiler's module checker.
The KRS observer loads that workspace into the source module graph and runs `starstream-typecheck:graph`.
The required projection compares acceptance or the first entry body diagnostic family.
Successful KRS cases require a published checked module graph.

The native observations were cross-checked with the archived Starstream checker at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
All 20 required comparisons passed locked, including the block and conditional callee controls.

Grouped local functions, prelude constructors, imported qualified constructors, UTXO constructors and methods exercise the existing direct call model.
The rejected inputs distinguish errors inside the callee from known non-callable values.
An outer argument with a missing name, a later statement, and an integer width error in a callee block exercise the ordering boundary.

The report-only projection records native acceptance of function-valued blocks and conditionals.
At `87d5d7ad`, those two fixtures return `4`.
The backend dispatches directly to the common declaration in both `({ error; inc })(3)` and `(if (choose()) { inc } else { inc })(3)`, even when `choose()` traps.
A local initialized from `inc` fails code generation with an unknown name, and a conditional with two distinct functions of the same signature fails with an unsupported function pointer.
Different signatures fail checking.
Returning a function with the default Unit result fails checking, and the tested explicit function type spellings fail parsing or annotation resolution.
The source spec describes calls through function names.
Computed head evaluation and the boundary for callable values remain open. [Call expressions](../../../../../docs/language-spec.md#expressions)

Native inference creates a fresh type variable for `error` and reports E0029 when it is used as the callee.
Both `error()` and `(error)(missing)` check that boundary, including the priority over an unbound argument.
The same rejection applies to a block ending in `error` and a conditional whose branches both end in `error`.
The checker collects the callee's type constraints first, then follows the terminal plans to classify the inferred result.
The fixtures check that the non-callable failure precedes outer argument lookup and late width validation, while an intrinsic unbound name in the callee still takes precedence.

Run from `semantics/starstream-krs` with the pinned native oracle configured.

```sh
leaf=typecheck/kink/postfix-calls
bun typecheck/kink/upstream/checked-facts/build-native.ts typecheck/kink/name-resolution/native-check.rs "$leaf/.native-check-oracle"
krs kink emit --corpus typecheck/kink/postfix-calls
krs kink compare --corpus typecheck/kink/postfix-calls --locked
```

Set `STARSTREAM_MODULE_CHECK_ORACLE` to reuse a pinned module-checker executable.

## Direct checker rules

The [direct rule corpus](direct/FLOW.toml) feeds the same local fixtures to the standalone checker.
The patterns observe the checked local call target and the order in which the checker reports callee errors.
The mutations remove grouping resolution, callee constraint collection, or one of the known non-callable decisions.
All 13 exact pattern claims and five authored mutations passed locked after joining the computed-callee change.
The first targeted run killed the new mutation with `block-trap-callee-before-width`.
The earlier nine-fixture checkpoint covered 375 of 3,971 Tier-one obligations for the standalone checker. [Earlier evidence](evidence.toml)

```sh
leaf=typecheck/kink/postfix-calls/direct
krs kink emit --corpus "$leaf"
krs kink query --corpus "$leaf" --lock "$leaf/kink.lock" --locked
krs kink run --corpus "$leaf" --jobs 2 --compile-workers 2 --locked
krs kink coverage --corpus "$leaf" --tier 1
```

## Native callable values

The written language specification requires a function name in callee position.
It places callee evaluation before argument evaluation. [Function-call semantics](../../../../../docs/language-spec.md#expressions)

The pinned checker infers a callable signature for several broader callee forms.
Its function type also carries an optional static declaration identity.
When two compatible function types unify, the compiler keeps this identity if the declarations agree. [Function type](../../../../../starstream-types/src/types.rs#L84) · [Type unification](../../../../../starstream-compiler/src/typecheck/infer.rs#L4945)

With `fn inc(value: i64) -> i64 { value + 1 }` and `fn mul(value: i64) -> i64 { value * 2 }`, the pinned native Core Wasm and component probes observed these outcomes in a script returning `i64`.

| Script body | Native checker | Native backend or result |
| --- | --- | --- |
| `(inc)(3)` | Accepts | Returns 4 |
| `let target = inc; target(3)` | Accepts | Codegen reports `unknown name inc` |
| `({ inc })(3)` | Accepts | Returns 4 |
| `(if (true) { inc } else { inc })(3)` | Accepts | Returns 4 |
| `(if (false) { inc } else { mul })(3)` | Accepts | Codegen reports `function pointers not supported` |
| `({ return 9; inc })(3)` | Accepts | Returns 4 |

The pinned backend dispatches a named target from its checked type.
It evaluates the receiver of an immediate typed method access. The computed-head probes also returned 4 when the callee block prefix or conditional test would trap. [Native call lowering](../../../../../starstream-to-wasm/src/lib.rs#L3752)

The frontend and backend observations leave the behavior of computed callee evaluation open.
Supporting it in KRS would require a checked callable signature and a callee expression that can be evaluated before its arguments.
That artifact could retain a known target for direct dispatch and carry a method's evaluated receiver across suspension.

### Computed-head admission decision

The current call rule admits named heads. The KRS checker also resolves the checked direct forms exercised by the existing grouped, qualified, and method fixtures.
The locked static peers hold on 20 cases. The two report-only computed-head cases record native acceptance and KRS's unsupported body form.

Keep those observations open until the language specifies computed-head admission. Native inference retains the callee expression and its signature. Its optional common declaration identity enables direct dispatch. Native lowering uses that identity to skip the broader head, even for the pinned cases `({ error; inc })(3)`, `({ return 9; inc })(3)`, and a same-target conditional with a trapping condition. All three return `4` in the saved native observations. They distinguish native lowering from a policy that evaluates the head before evaluating any arguments.

If computed heads are admitted, the smallest initial boundary is immediate invocation with one statically known helper target on every normally completing path.
Check the head's intrinsic errors and callable signature before the arguments. Preserve the head's ordinary computation and abrupt control in the checked artifact. On normal completion use the common declaration for direct invocation.
This can use the existing checked block and discard forms to sequence a head computation before a typed direct call. The head consumes its local result within that block. An explicit return still targets the enclosing callable. [Checked expressions and bodies](../../../typed-ast/src/lib.rs)

The pure block and same-target conditional should then return `4`. A trapping head should trap before arguments, and the early-return head should return `9`. These are proposed source-semantics expectations for that admission policy. The pinned outcomes remain useful as observations of the native backend.
Local storage of function values, different-target joins, and computed method receivers require additional value and dispatch rules.
