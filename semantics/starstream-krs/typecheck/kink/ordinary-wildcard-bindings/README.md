# Ordinary wildcard bindings

The wildcard `_` evaluates and discards the initializer without adding a lexical name.
A name such as `_name` is an ordinary identifier.
An explicit annotation still checks the initializer's type, and a public wildcard still requires a public initializer.

The exact frozen controls cover all four qualifier modes, inferred and annotated types, continuing and terminal declarations, repeated wildcards, and reads and assignments to `_`.
The [guest corpus](../../../interpret/kink/ordinary-wildcard-bindings/README.md) observes both discarded initializers and the value of an underscore-prefixed name.
