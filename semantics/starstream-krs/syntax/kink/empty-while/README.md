# While-body syntax

While statements use the same braced-block syntax as conditional branches. The checker enters a lexical scope for the loop body and checks its discarded value. An empty body is a unit block.

This corpus includes the verbatim Spinner source from `starstream-ledger/tests/ledger.rs::rpc_trap` at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`, the original statement parser's `while_loop`, and the existing `while-scope` runtime fixture. Four accepted controls cover a final empty loop, an empty loop before a tail value, two sequential empty loops, and a nonempty loop. Three malformed cases exercise the condition and required braces.

The native peer uses the same typed AST projection used for other parsing cases. It compares ten acceptance or rejection results and seven normalized ASTs. The syntax corpus does not invoke Spinner's nonterminating method.

```sh
leaf=syntax/kink/empty-while
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run syntax "$leaf" compare --locked --jobs 2
```

`STARSTREAM_WHILE_NATIVE_AST` selects the parser projector built at the target pin. The workspace native oracle can also replay the normalized shape comparisons after its projector has been rebuilt.
