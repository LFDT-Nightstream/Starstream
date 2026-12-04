# Parser production coverage

KINK Tier 1 reports which syntax productions a counted sentence inspects, takes as an operand, or builds.
Nested productions can enter through a source parser and survive in the published AST without that kind of runtime use.
The pinned implementation describes its metric in `krs/crates/krs-cli/src/kink/syntax.rs`.

The Starstream parser reduces `A<B<>>` to an AST containing `OpenGenericItems::EmptyTail`.
The locked corpus compares that AST with frozen native Starstream and matches the empty-tail term in two source programs.
The grammar mutation that requires an extra closer is killed by the existing `annotation-empty-generic-arguments` program.
On the same definition, Tier 1 reports the production `openGenericItemsEmptyTail` as `unreached` with an empty `reached_by` list.

Expose parser-production use as a separate family, including the program ID and whether the production appears in the accepted parse.
Keep counted-sentence reachability so a checker or interpreter can still show which productions its rules use.
In Starstream, the parser family should report the two explicit empty-tail witnesses, and a filled inner list should exercise a different production.
The malformed neighbors must still be rejected.

From `semantics/starstream-krs`, use KRS pinned at `69d19e5b4ad58098c3338947be32229ab6a20e2c` and the following corpus.

```sh
leaf=syntax/kink/language/empty-generic-tail
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --locked
"$KRS" kink coverage --corpus "$leaf" --tier 1 --locked
```

The [corpus provenance](../syntax/kink/language/empty-generic-tail/PROVENANCE.toml) binds the locked claims and the Tier 1 result.
