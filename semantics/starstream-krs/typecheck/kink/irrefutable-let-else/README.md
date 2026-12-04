# Irrefutable structured bindings with a fallback

Fourteen authored inputs compare canonical KRS graph checking with the native source checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Ordinary records and flat or nested irrefutable tuples check with a diverging fallback.
The checked graph publishes the same definitions for the tuple with a fallback and its plain control, and for the record with a fallback and its annotated plain control.

The negative controls verify initializer failure before fallback analysis, fallback failure before pattern binding, required divergence, and separation of the incoming, fallback and success scopes.
A return in the fallback leaves the success path's return requirement in force.
The checker analyzes the fallback before publishing the ordinary binding continuation.
The execution artifact uses the existing binding and projection terms.
The direct checker patterns verify typed binding publication, fallback divergence, and fallback typing before pattern binding.
The empty record fallback kills the mutation that skips checking the unreachable fallback. [Direct hill-climb](hill-climb/FLOW.toml)

Unannotated ordinary record binding without an else remains outside this comparison.
A nested refutable literal needs a runtime pattern test.
Annotated and mutable tuples with a fallback need separate syntax work.
All selectors here are authored controls.

Use the [existing module checker](../name-resolution/native-check.rs) built at the frozen pin and set `STARSTREAM_MODULE_CHECK_ORACLE`.
Run from `semantics/starstream-krs` with KRS configured.

```sh
leaf=typecheck/kink/irrefutable-let-else
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
