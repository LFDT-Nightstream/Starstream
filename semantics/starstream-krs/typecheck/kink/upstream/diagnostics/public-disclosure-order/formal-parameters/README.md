# UTXO formal visibility and call diagnostics

The native oracle uses Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Both observers typecheck the same source bytes through their module graph entry points.

The public-formal control uses an ordinary private caller parameter as the actual input to a constructor and a public method.
Their declared `pub` formals are public inside the callee and can be stored directly.
Native call checking enforces the argument types. Native formal binding determines visibility inside the body. [Native formal binding](../../../../../../../../starstream-compiler/src/typecheck/infer.rs#L2113), [native call arguments](../../../../../../../../starstream-compiler/src/typecheck/infer.rs#L3822)

| Case | Ordered diagnostic families |
| --- | --- |
| Public formals with private caller actuals | Admitted |
| Private constructor formal stored directly, followed by a bad method argument | E0045, E0031 |
| Private method formal stored directly, followed by a bad method argument | E0045, E0031 |
| Adding disclosure at the method storage write | E0031 |
| Broken public method RHS, followed by a bad method argument | E0001, E0031 |
| Broken ABI method RHS, followed by a bad method argument | E0001, E0031 |

Constructor bodies already used the declaration recovery path.
The public and ABI method body checks keep their structured failure through method publication and stop the containing UTXO at its first error.
The module checker retains that error and checks later declarations against the registered signatures.
Failed modules publish no checked graph.

The comparison records ordered type diagnostic families. Checked storage expression facts, warning order, and native byte labels have separate observers.

From the language workspace with the pinned native oracle configured:

```sh
leaf=typecheck/kink/upstream/diagnostics/public-disclosure-order/formal-parameters
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```
