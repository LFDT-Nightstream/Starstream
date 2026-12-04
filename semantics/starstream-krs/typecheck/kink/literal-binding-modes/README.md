# Literal binding modes

The checker checks the initializer, annotation and disclosure before the fallback.
It checks the literal against the initializer type after the fallback has been checked for divergence.
A unit binding without a fallback evaluates its initializer and continues.
An integer or Boolean literal binding without a fallback requires an irrefutable pattern and reports E0057 when the initializer type matches.

The exact-source comparisons cover all four qualifier modes with and without annotations for integer, Boolean and unit literals.
Additional controls cover terminal statements, radix literals, width constraints and diagnostic precedence.
The [guest peers](../../../interpret/kink/literal-binding-modes/README.md) observe both success and fallback after the unit initializers run.
