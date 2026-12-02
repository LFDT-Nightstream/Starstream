# Closed prelude enum annotations

`Option` and `Result` share argument resolution and use the existing structural enum type in the checked program.
`Result<T, E>` has case order Ok, Err, with the corresponding payload type for each case.
The checker publishes closed enum parameters and references through the ordinary typed value forms.

The corpus compares acceptance and diagnostic families for direct, nested, and trailing-comma type applications, plus malformed arity and argument errors. It includes the exact original missing and excess Option argument tests for E0042.
Option controls cover its existing payload match and preserve the native order when an argument type error precedes an arity error.
Bare `Option` and `Result` names in a value position report E0001.
The named-pattern and constructor dependencies remain separate from this corpus. [Dependency audit](DEPENDENCIES.md)

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun progress.ts run typecheck typecheck/kink/result-annotations compare --locked
```
