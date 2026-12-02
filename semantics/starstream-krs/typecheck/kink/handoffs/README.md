# Checked graph handoff

The flow compares the KRS graph checker with the native compiler on the shared source fixtures.
It observes the declared entries, resolved import targets and signatures, the typed first initializer of `run`, and the rejection diagnostic family.
The syntax handoff corpus compares source dependency edges.
The force-entry case uses the same source and records its imported script as local to the selected artifact.
The required `checked-handoff` check compares both checkers. The transport definition supplies the input and observation types.
Per-subject rows compare with the transport's empty observation and are report-only.

The KRS transport identifies source modules and declarations.
It currently emits `Unlocated` for call and import occurrences because the typed parser API exports no byte spans.
The projection therefore omits locations.
The native diagnostic snapshot preserves the original rendered location. [KRS source origin request](../../../docs/krs-typed-source-origins.md)

```sh
"$KRS" kink compare --corpus typecheck/kink/handoffs --locked
```
