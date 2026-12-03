# Value-position match checking

The two original prelude selectors use their exact source inputs. Seven controls exercise lexical shadowing, an arm without a tail, abrupt versus ordinary completion, an invalid enclosing return, nested arguments and operands, and a constructor yield followed by a value.

The checked expression carries the existing typed control body and a result type. An ordinary tail delivers its value to the surrounding expression. An explicit return exits the enclosing callable. The constructor case follows the selected arm through its post-yield statements to infer its value. [Guest comparisons](../../../interpret/kink/graph/match-values/README.md)

Nested variant payload patterns in the original `match_expression.star` fixture have a separate coverage obligation.

Run from `semantics/starstream-krs` with `KRS` and the native checker oracle configured.

```sh
bun progress.ts run typecheck typecheck/kink/match-values compare --locked --jobs 2
```
