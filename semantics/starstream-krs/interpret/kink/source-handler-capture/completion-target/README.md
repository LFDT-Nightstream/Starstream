# Handler capture at the completion target

The three cases use the unchanged [handler checker fixture sources](../../../../typecheck/kink/upstream/diagnostics/handler-capture/fixtures).
The source comparison checks that the ordinary KRS graph checker and native Starstream at `583a8b2511f3ada84e9d10e2977b357e8bbc468a` admit them without diagnostics.
The native snapshot records structured diagnostics from `compile_contract` on the same checked modules.

| Source | Native lowering at the target | Independent KRS guest witness |
| --- | --- | --- |
| `read-after-subject-mutation.star` | Unknown `count` at bytes `[221, 226)` | The handler and enclosing continuation emit `Log(2)` in order. |
| `assignment-unknown-name.star` | Unknown `count` at bytes `[140, 145)` | The caller reads the handler's write and returns 3. |
| `nested-captures.star` | Unknown `count` at bytes `[234, 239)` | The nested handler writes the enclosing place and the caller returns 7. |

The target lowering failures preserve the earlier observations for these sources. [Earlier native reports](../nested-formal/README.md)
The [live-place guest corpus](../live-places/README.md) checks the published capture identities, scalar results and release of live places as a separate execution witness.
Persistence across a constructor yield remains a separate policy decision.

The native build reads the completion pin from the roadmap and uses the existing archived compiler builder.
The adapter verifies the attested executable and Rust observer source digests before running the exact fixture bytes.

Run from `semantics/starstream-krs` with `KRS` configured.

```sh
leaf=interpret/kink/source-handler-capture/completion-target
bun "$leaf/build-native.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```

A reused build can be selected with `STARSTREAM_COMPLETION_HANDLER_CAPTURE_ORACLE` and its adjacent `.provenance.json`.
