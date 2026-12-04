# Whole checked bodies of the original tuple and match fixtures

Both peers check the exact original inputs from Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The projection enumerates each checked module and verifies the complete body inventory before comparing it.

| Original fixture | Checked routines in source order | Embedded tests |
| --- | --- | ---: |
| `tuple.star` | `swap`, `nested`, `sum_pair`, `run_tuples` | 0 |
| `match_expression.star` | `match_foo`, `match_with_wildcard`, `match_literal`, `match_point`, `get_bar` | 0 |

The normalized match records one subject evaluation, ordered alternatives, typed field paths for guards and bindings, and the checked body of every arm.
It retains nested variant discriminants, checked field types, the order of tuple and record fields, scalar literals, helper targets, and the order of operands and arguments.
The normalization also compares the ordered structural layouts of the named type declarations.

KRS stores a matched subject in a synthetic slot. The observer requires each recognized guard and binding to refer to that exact checked subject and retains its expression once.
Pure tuple and record projections use the resolved product shape and field order. A wildcard adds no guard or binding to the path.
Native pattern names and KRS payload slots are represented by the scoped field path they name, preserving each binding and its later references.
This normalization reflects the checked binding identity. Source-written binder spelling and source spans have separate evidence.
KRS's final exhaustive Boolean branch omits its literal test. The native projection drops that test only when two single tests on the same checked path require opposite Boolean values.
Both alternatives and their bodies remain in order.
The native inference logs, guest execution, and emitted Wasm remain separate. [Original selector](../../../../../../../starstream-to-wasm/tests/snapshots.rs#L121) · [KINK lock](kink.lock)

Run from `semantics/starstream-krs` with the pinned KRS executable configured.

```sh
leaf=typecheck/kink/upstream/checked-facts/wasm-complete-pattern-bodies
bun typecheck/kink/upstream/checked-facts/build-native.ts typecheck/kink/upstream/checked-facts/native.rs "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
