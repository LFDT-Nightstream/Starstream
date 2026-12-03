# KRS emits an ambiguous alias on a list pattern

KRS accepts a nonempty list alias in an equation and the compiled KRS runner executes it. The K emitted for KINK admits two parse trees for the same pattern, so KINK refuses the entire definition before considering inputs.

The warning publisher originally included this pattern.

```rust
warned_script: (name, parameters, BodyReport::Checked(body, warnings @ [_, ..])) =>
    DeclarationCheck::Reported(PublishScript(name, parameters, body), WarningGroup::Routine(name, warnings));
```

With k-rust `69d19e5b4ad58098c3338947be32229ab6a20e2c`, `krs kink emit` rendered the argument as `( ListItem(_:BodyWarning) _:List #as Warnings:List )`. `krs kink compare` refused it with `Parsing ambiguity`. One parse attaches `#as` to the whole list and the other attaches it to the tail.

The current equation binds the first warning and the rest separately. To reproduce, restore the original pattern and its `warnings` argument in a copy of `typecheck/src/declaration.rs`, emit `typecheck/kink/effect-signatures`, and run that corpus's comparison. A regression in k-rust should verify that the emitted alias covers the whole list and that the emitted definition agrees with the direct KRS run on a list with multiple warnings. [Current publisher](../typecheck/src/declaration.rs)
