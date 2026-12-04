# Tuple alias checker patterns and mutations

The exact helper-result and wrong-annotation witnesses come from the [checker corpus](../FLOW.toml).
The two mutations remove the declared tuple return hint and the member diagnostic selection.
The patterns require a checked artifact for the admitted alias and the member error for the incompatible annotation.

From the Starstream semantics workspace, run:

```sh
leaf=typecheck/kink/tuple-let-else-modes/constructors/alias-hill-climb
"$KRS" kink query --corpus "$leaf" --full
"$KRS" kink run --corpus "$leaf" --full --jobs 2
```
