# Nested variant patterns in the guest

The native peer invokes the original `match_expression.star` export `get_bar` and an appended test that exercises nested success, nested failure and later fallback, and ordinary flat and record-payload arms. The generated KRS inputs are the canonical checked source graphs of those same files. The guest and native comparison reads scalar application payloads and completion.

```sh
bun interpret/kink/graph/nested-variant-patterns/generate.ts
"$KRS" kink compare --package starstream-interpret --definition run --corpus interpret/kink/graph/nested-variant-patterns --jobs 1 --output json
"$KRS" kink compare --package starstream-interpret --definition run --corpus interpret/kink/graph/nested-variant-patterns --jobs 1 --output json --locked
bun interpret/kink/graph/nested-variant-patterns/hydration.ts
```

The separate hydration probe calls one constructor twice. A nested field mismatch and an outer tag mismatch reach the same wildcard arm. Its checked yield occurs once, its two suspensions have the same point, and the failed nested candidate's earlier capture does not enter the activation. The probe extracts the live point, storage, arguments and locals, and restores them into a fresh guest. It observes the post-yield application payloads 2 and 11 and retirement. The native checker accepts the same file. The native core Wasm adapter declines it with `TODO: Component ABI for function with too many params`, so this fixture contributes KRS snapshot evidence and native static evidence.

## Checked representation

`MatchVariants` holds source-ordered cases with recursive payload bindings and a single explicit default. A candidate's bindings become live only after all of its nested tags match. The guest evaluates the subject before selecting rows and lowers each source arm body once. The snapshot reader traverses the ordered cases and default with the same yield numbering.

Specializing by tag is a possible runtime dispatch optimization. Expanding the checked tree separately for each tag repeats the wildcard or overlapping later row in every matching branch. A shared decision table could avoid repetition with branch references, but the ordinary ordered rows already preserve the required source body and yield identities in the existing Code and activation model.
