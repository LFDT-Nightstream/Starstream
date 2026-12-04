# Comments between formal-list tokens

The language specification allows comments between terminal tokens.
This corpus exercises all ten formal-list comment positions from the parent corpus and the original Tree-sitter comments case.
The pinned native parser rejects every one at `/`. Its formal-list parser uses whitespace padding at these positions.
[Language specification](../../../../../../docs/language-spec.md#comments-and-whitespace) · [Native formal parser](../../../../../../starstream-compiler/src/parser/definition/function.rs#L12)

| Source | Native refusal at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` | Expected normalized AST |
| --- | --- | --- |
| Original Tree-sitter `comments` source | `found '/' expected identifier, or ')'` | `script fn main() {}` |
| Existing `different-formal-comment-before-colon` source | `found '/' expected identifier, or ':'` | `fn documented(x: i64) {}` |

The original Tree-sitter input includes its shebang and leading line comment.
Six controls cover the normalized declarations after removing the comment inside the formal list. Native and KRS agree on all six ASTs.
Eleven KRS pattern claims require the corresponding AST on each original input.
The optional native comparison records the original refusals as differences. The required `native-comment-rejection` view snapshots each native refusal and its message.
[Original Tree-sitter source](../../../../../../tree-sitter-starstream/test/corpus/comments.txt) · [Existing formal-list source](../FLOW.toml) · [Patterns](PATTERNS.toml)

The replay at `583a8b2511f3ada84e9d10e2977b357e8bbc468a` reproduced all 11 native diagnostics and six erased-comment ASTs and confirmed all 11 declared KRS AST claims.
The completion receipt records the exact input and snapshot digests. [Completion-target receipt](completion-target.toml)

The exact skipped source ranges remain open.
The AST observations cover declarations and expressions.
[Typed source origins request](../../../../docs/krs-typed-source-origins.md)

From `semantics/starstream-krs`, replay with the existing native oracle and a configured KRS executable.

```sh
leaf=syntax/kink/formal-lists/comment-placement
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --full --locked
```

To recapture the native refusals with the pinned oracle, run `"$KRS" kink accept --corpus "$leaf" --projection native-comment-rejection`.
In the full query report, each claimed row must hit on its declared program. The lock records one witness per pattern obligation.
