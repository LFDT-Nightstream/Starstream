# Cardano ledger interface for Starstream

[Starstream WIT bindings](starstream-wit-bindings.json) provide the checker with the source names, WIT identities, and signatures of the Cardano context functions.
The bindings follow the native [Cardano WIT interface](../../starstream-to-wasm/wit/cardano.wit).

A Cardano host supplies the values and their ledger context.
Starstream checks calls against the supplied signatures and suspends the guest at runtime until the host replies.
The comparison fixture uses supplied context values.
Cardano ledger state and transition semantics remain open.
The repository’s own ledger has a separate interface in [starstream-ledger](../../starstream-ledger/).
