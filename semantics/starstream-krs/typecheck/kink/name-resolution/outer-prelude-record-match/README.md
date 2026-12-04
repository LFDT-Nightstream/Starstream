# Record payloads of outer Option and Result match arms

The exact checked inputs distinguish the written record used by an arm from the structurally compatible payload layout.
The canonical Option arms are exhaustive.
A same-shaped record with a different written declaration does not cover the subject's record head.
A duplicate canonical Some arm is redundant.
The wrong payload type and wrong outer scrutinee controls reach their separate diagnostics.

The two Result admission controls place the record under Ok and Err, respectively.
The checked graph for the Option guest selects the embedded `Observe` test.
The KRS guest and frozen Wasmtime both emit `[41, -1]` for Some and None.
The comparisons cover module diagnostic identities, graph admission or rejection, and that guest's ordered scalar events.

[NATIVE-RECEIPT.json](NATIVE-RECEIPT.json) binds exact source and native observer hashes at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the prepared frozen module-check executable and `STARSTREAM_DISCLOSURE_NATIVE` to the pinned disclosure observer directory.

```sh
leaf=typecheck/kink/name-resolution/outer-prelude-record-match
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
