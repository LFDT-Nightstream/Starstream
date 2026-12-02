# Syntax handoff cases

The [AST flow](ast/FLOW.toml) compares complete KRS parser terms with projections of the native parser AST for the four shared sources.
The incompatible-argument source parses successfully, so rejection belongs to static checking.

The [source graph flow](graph/FLOW.toml) passes the same file names and contents to the Bun loader and the native compiler's module loader.
The pair check compares module IDs, declarations of `contract;`, entry selection, ordered path edges, and the modules reachable from the requested entry.
The forced-entry case exercises a module selected as an entry without a `contract;` declaration.
The empty-module case exercises discovery of a file with no declarations alongside a contract entry.
The Bun adapter also requires every dependency to appear before its importer in the graph it passes to the checker.
The KRS fixture facet supplies input and observation types for the pair check. The two loaders perform filesystem resolution.
The per-implementation views report differences from the fixture transport's empty observation cells. The required `resolved-source-graph` check compares the two loader answers.

The [upstream loader flow](../module-graph-upstream/direct/FLOW.toml) uses the same observation schema for its seven workspaces. For rejected graphs, its required pair check compares typed diagnostics, including the importing module index for path errors and the cycle path.

From the Starstream KRS workspace, using its configured KRS executable and a current native oracle:

```sh
"$KRS" kink compare --corpus syntax/kink/handoffs/ast --output text
"$KRS" kink compare --corpus syntax/kink/handoffs/graph --output text
```

## Source locations

The source graph retains the module that owns each parsed AST and its written imports. The current KRS parse facet's encoded terms do not expose byte ranges for AST nodes.
The native parser supplies exact diagnostic locations through its own module IDs and spans.
The loader comparison observes the importing module index for resolution errors. Comparing byte ranges and parse errors through that same boundary depends on structured parser diagnostics and source locations from KRS.

**KRS tooling request.** Expose the parser's recorded source locations to typed consumers of a KRS parse, including the Bun/Wasm API. A sidecar keyed by paths in the typed term could preserve the existing term schema while identifying nested nodes and repeated occurrences independently. Include source identity and start and end byte offsets. k-rust supports location wrappers for K sorts declared with `[locations]`; preserving those in the existing typed Starstream terms would require a coordinated schema change.
