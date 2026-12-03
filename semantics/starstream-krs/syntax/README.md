# Starstream source syntax

KRS reads the `#[k::syntax]` productions and precedence declarations to turn `.star` text into terms. For example, the addition production constructs `Add`, and multiplication precedence determines the children of `1 + 2 * 3`. [Expression grammar](src/lib.rs)
The `parse` facet takes the grammar's `SourceFile` term and uses `ProgramOf` to normalize its optional shebang and declaration list into a `SourceProgram` AST. The Bun loader runs the facet for each file and uses the ASTs to build a `SourceModuleGraph` with workspace-relative IDs, direct import edges, and contract entries. [Parse facet](src/parse.rs) · [Module loader](module-graph.ts)

[Syntax parity inventory](PARITY.toml) records compared behavior and remaining grammar, lexical, source location, and module discovery work against the pinned native parser.

## Corpus evidence

- [Upstream parser cases](kink/upstream/FLOW.toml) compare acceptance and parsed declarations and expressions against the native parser.
- [Language cases](kink/language/FLOW.toml) compare contextual names, operator precedence, loops, shebang files, effect handlers, empty typed function and script bodies, and trailing formal separators. These comparisons end at the parsed AST. The native adapter uses the source and native parameter spans to observe optional separators.
- The [type annotation cases](kink/language/FLOW.toml#annotation-acceptance) compare nested generic and tuple annotations, qualified names, and malformed neighbors. The flow reports the remaining acceptance differences for a compact assignment after a generic annotation, generic arguments on the unit type, and an interior space in the unit annotation. [Syntax parity inventory](PARITY.toml)
- The [aggregate cases](kink/language/FLOW.toml#aggregate-acceptance) compare empty declarations, tuple and record variant payloads, nested and qualified record expressions, trailing commas, and malformed neighbors. The flow records four places where the native parser rejects comments allowed by the language spec. [Syntax parity inventory](PARITY.toml)
- The [call cases](kink/language/FLOW.toml#call-acceptance) compare named callees with one to five segments, nested calls, postfix field and method access, trailing commas, and malformed separators. Longer paths use the recursive qualified name in the source AST. Resolving those paths belongs to the checker.
- [Source file cases](kink/source-files/FLOW.toml) compare acceptance and ASTs for empty and shebang-only files. The same flow records differences for layout at file boundaries.
- [Identifier cases](kink/identifiers/FLOW.toml) compare contextual words as names and reject all native reserved words as function names. The same flow records the Unicode differences.
- [Numeric lexing cases](kink/lexing/FLOW.toml) compare compact arithmetic, decimal and radix magnitudes, unary negation, and rejection of malformed literals, unary plus, and signed patterns. The syntax facet uses KRS's unsigned integer lexer. Negation remains an expression in the AST.
- [Wasm source acceptance](kink/wasm-upstream/acceptance/FLOW.toml) sends the original single-file native Wasm fixtures through the two parsers. [Native AST snapshots](kink/wasm-upstream/FLOW.toml) retain the compiler's original debug-format evidence through a typed snapshot input facet.
- [Tree-sitter fixture acceptance](kink/tree-sitter-upstream/FLOW.toml) records parser agreement and the disagreement about a block comment inside an empty function parameter list.
- [Syntax handoff cases](kink/handoffs/README.md) compare the ASTs and module graph used by the checked artifact and transaction milestone.
- [Upstream loader cases](kink/module-graph-upstream/direct/FLOW.toml) compare both loaders on the seven original native workspaces. The comparisons cover resolved graph structure, a cycle chain, and missing and nonrelative imports. [Native snapshots](kink/module-graph-upstream/FLOW.toml) retain the original migration evidence.

The source AST comparisons cover syntactic structure. Native source spans and comment metadata have separate evidence requirements.
