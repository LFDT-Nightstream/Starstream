# Implementation-only fixture inputs for KINK

The Starstream graph checker consumes a serialized source AST for each module and a table of resolved module identities.
The native graph checker must start from the original source bytes to serve as an independent reference.
The same distinction applies to execution from a checked module graph.

KINK `given = "inputs"` currently sends the specification's typed inputs to the implementation.
Starstream's execution corpus uses a fixture configuration inlet for the original source bundle.
The inlet exists for the oracle, and projecting it out of the result leaves it in the specification's input schema.
A typed graph comparison needs the same facility without extending the public checker configuration.

Allow a case to provide additional inputs for a named implementation.
For example, a mechanism could let the existing case file declare a source bundle by data-file reference.

```toml
[inputs]
PGM = { "$data-file" = "parsed-graph.json" }

[implementation-inputs.native-starstream]
source_bundle = { "$data-file" = "source-bundle.json" }
```

The external request should have a separate field for implementation-only inputs, so the specification's typed input names retain their current meanings.
KINK should resolve fixture paths under the same corpus-root rules as other case data files.
Changing only an implementation fixture should invalidate that implementation's comparison answer and comparison lock.
The specification run and coverage should retain their current inputs and cache identity.
Existing cases and adapters should keep the same protocol behavior when no additional inputs are declared.
