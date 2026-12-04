# Irrefutable let-else execution

The authored source runs the record and tuple bindings through the ordinary checked graph and guest interpreter.
Both guests emit `[11, 7, 12, 8]`.
Events 11 and 12 come from the two initializers, each evaluated once.
Events 7 and 8 report the projected bindings.
The fallback event from either discarded path would change this sequence.

The scalar source emits `[11, 12, 14, 43]` in both guests.
The first two events show that the annotated and inferred wildcard initializers run once each.
The third comes from the initializer for the mutable ordinary name `_name`.
The last reports the value after assignment.

The native peer uses the [scalar-event observer](../disclosure-execution/README.md) built at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Set `STARSTREAM_LET_ELSE_GUEST_NATIVE` to its executable and provenance directory.
Run from `semantics/starstream-krs` with KRS configured.

```sh
leaf=interpret/kink/irrefutable-let-else
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
