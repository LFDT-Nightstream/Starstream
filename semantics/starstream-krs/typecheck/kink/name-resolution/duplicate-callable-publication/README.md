# Duplicate helper publication

These five authored two-file cases exercise the first published signature of a duplicated helper through named and namespace imports. Every case also calls the later, independently declared helper. The reversed provider controls for the order of the two signatures.

The frozen native module checker reports E0013 in the provider for each case. Using the second signature also reports E0031 in the importing module. Compare ordered diagnostics by module, code and severity. The exact source digests and frozen observation pin are recorded in PROVENANCE.toml.

Set `STARSTREAM_DUPLICATE_CALLABLE_NATIVE_ORACLE` to the attested frozen module-check executable.
The native observer checks its digest before evaluating the workspace.
The KRS observer checks the same workspace through the static graph, where the first successfully typed signature remains published after the repeated declaration.
All five comparisons passed locked replay.
