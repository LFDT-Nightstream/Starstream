# Definite consumption of a local UTXO binding

`resume-before-same-binding.star` constructs a local UTXO, invokes its public `step` method, and reads through the same binding. The checked constructor yields immediately. Its continuation returns Unit, which consumes the UTXO. The resolved public method executes `resume` immediately. The caller retains the binding's checked local slot across both calls. [Constructor lifetime](../../../../../docs/language-spec.md#functions) · [Caller flow typing](../../../../../docs/language-spec.md#utxo-methods-and-coroutine-lifetimes)

Starstream accepted the exact source at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The locked replay at `583a8b2511f3ada84e9d10e2977b357e8bbc468a` preserved that admission in `pinned-observation-of-known-consume`. The independent KRS pattern requires `consumed-resource-reuse` and an unpublished checked module graph. [Language decision](../../../docs/open-language-decisions.md#what-facts-survive-a-utxo-resource-transition)

A storage write in `step`, a second yield before return, or a separate allocation of the same declared resource leave the final method call admissible. The remaining previously audited controls retain their observed admission. This check tracks directly constructed local slots in straight-line callers with resolved current continuations. Its analysis stops at control-flow boundaries, discards facts after unknown evaluation, and adds no identity for a copied local. Alias invalidation, branch joins, loops, intermodule continuation summaries, and tracking after re-yield remain open.

The `forget-constructor-continuation` mutation removes the allocation proof. The known-consumption witness then changes admission under the `same-binding-lifetime` projection.

The leaf reuses the source parser and `starstream-typecheck:graph` entry. The two compiler observations are static. A runtime witness would require executing the transaction separately.

Run from `semantics/starstream-krs` with the KRS CLI at `69d19e5b4ad58098c3338947be32229ab6a20e2c`. Set `STARSTREAM_MODULE_CHECK_ORACLE` to the pinned source checker. The build command can create the default local executable if needed.

```sh
leaf=typecheck/kink/definite-resource-reuse
if [ -z "${STARSTREAM_MODULE_CHECK_ORACLE:-}" ]; then
  bun typecheck/kink/upstream/checked-facts/build-native.ts \
    --revision 583a8b2511f3ada84e9d10e2977b357e8bbc468a \
    typecheck/kink/name-resolution/native-check.rs "$leaf/.native-check"
fi
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --jobs 1 --compile-workers 1 --locked
```
