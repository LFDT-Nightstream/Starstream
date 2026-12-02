# Reuse collection when parsing through one KRS facet

The module-recovery comparison parses two small Starstream source files through the `starstream-syntax:parse` facet before checking their module graph.
On the same host with a shared writable `KRS_STAGE_CACHE_DIR`, the live workspace took 164.3 seconds to load and parse both files. A three-crate mirror with byte-identical syntax, typed-artifact, and checker sources and manifests took 3.37 seconds.
Both runs used the pinned k-rust checkout. The mirror also produced the same structured module diagnostics in the locked comparison. [Exact source fixture and comparison](../typecheck/kink/name-resolution/module-recovery/FLOW.toml)

Measure workspace discovery, collection, compiled-stage lookup, and parsing separately for this command.
When the selected facet and its inputs are unchanged, reuse the earlier collection across parser invocations or report the input that requires collection again.
An unrelated workspace member should only invalidate the selected facet when it changes that facet's collected inputs.

The evidence locates the delay before graph checking. It leaves the relative costs of collection, staging, and process startup open.
