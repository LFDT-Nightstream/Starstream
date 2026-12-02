# Diagnostics for a qualified UTXO receiver

Importing the resource's module as `Resources` leaves the bare `Counter` namespace hidden. If the constructor appears as a method receiver, its name resolution failure takes precedence over errors from looking up or calling the method. The diagnostic names the missing namespace and its source module.

Three cases exercise the bare receiver, grouping around the receiver, and a call with arguments. All three select native E0017 for `Counter`. The qualified constructor is an acceptance control using the same provider file. The native peer observes structured diagnostics. Raw message formatting and labels are separate observations. [Guest ownership corpus](../../../../interpret/kink/graph/qualified-utxo/README.md)

Run from `semantics/starstream-krs` with `KRS` configured and the native oracle built.

```sh
leaf=typecheck/kink/name-resolution/qualified-receiver-diagnostics
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run typecheck "$leaf" compare --locked --jobs 2
```
