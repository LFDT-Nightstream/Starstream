# Closed effect signatures

The checker uses the shared prelude type scope to resolve effect parameters and return annotations. The type of a raise and the corresponding handler bind to the same resolved signature. The original imported TokenReleased handler and Option-valued effect sources compare checker admission. The authored controls exercise a Result return, an Option argument, a handled Option result, and an effect with both parameters and a result.

Named or package-qualified types outside this prelude scope still require the module's complete declaration environment.

Run from `semantics/starstream-krs` with `KRS` and the native checker oracle configured.

```sh
bun progress.ts run typecheck typecheck/kink/effect-signatures compare --locked --jobs 2
```
