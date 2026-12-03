# Observation-only views for KINK peer checks

The Starstream source graph, checked graph, and composed transaction flows use a typed fixture configuration to define the inputs and observable cells.
The actual observations come from two implementations, and a required `[[check]]` compares them directly.

Each implementation must currently declare a view for the projection.
Even with `required = false`, KINK reports differences between each implementation and the transport definition.
The transaction flow therefore reports 12 differences against the fixture configuration alongside six successful required peer checks.

Allow an implementation to supply a view to one or more `[[check]]` comparisons without producing a separate comparison against the definition.
The result should identify which source supplied each answer and distinguish a failed comparison from a missing answer.
A strict required peer check could also require evidence from every declared subject on each in-domain case.

The composed transaction flow exercises both survivor paths, a trap, and an invalid input export. [Handoff flow](../integration/kink/handoffs/FLOW.toml)

## Reuse the baseline end in a peer check

The public UTXO corpus compares termination and ordered events directly against native Starstream. A second check compares the same output method registrations. The KRS end carries source method names and the native output context carries their 64-bit digest limbs. The output peer normalizes the KRS method names, so it currently invokes `krs run` a second time for each input. An unlocked run passed all seven event comparisons and all seven output peers. A concurrent locked replay exhausted the per-implementation clock while rerunning the KRS guest. [Public UTXO corpus](../interpret/kink/public-utxo/FLOW.toml)

Allow a peer adapter to receive the existing baseline end alongside the typed inputs and return a projection over that end. Preserve the identity of the baseline definition and case in the resulting peer evidence. The same case should run once, and both native comparison rows and peer verdicts should remain identical under a locked replay when the projection is unchanged.
