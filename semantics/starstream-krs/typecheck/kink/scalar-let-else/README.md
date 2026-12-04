# Scalar names and wildcards in let-else

The checker preserves annotations and visibility and mutability qualifiers.
The wildcard `_` evaluates and discards the initializer.
A name beginning with an underscore binds an ordinary local.
The checker validates the fallback in the enclosing scope before publishing the success continuation.
Even an irrefutable binding requires a diverging fallback.

The first twenty controls reuse source from the [frozen parser corpus](../../../syntax/kink/let-else-blocks/scalar-names/README.md).
The remaining authored controls exercise fallback scope and precedence, duplicate bindings, immutable assignment, unknown and mismatched annotations, and the terminal success path.
The [guest peer](../../../interpret/kink/irrefutable-let-else/README.md) checks once-only execution of both wildcard initializers and an ordinary name.

Run from `semantics/starstream-krs` with `STARSTREAM_MODULE_CHECK_ORACLE` set to the frozen module checker for Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

```sh
leaf=typecheck/kink/scalar-let-else
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
```
