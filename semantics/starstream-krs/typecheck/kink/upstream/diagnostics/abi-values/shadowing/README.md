# ABI shadow binding identity

The pinned compiler stores a narrowing tracker with the variable and ABI spellings.
When a typed ABI receiver is a direct scoped name, call checking uses the closest tracker with that spelling.
This can charge an outer narrowing after a new local has shadowed it. [Pinned tracking](../../../../../../../../starstream-compiler/src/typecheck/infer.rs#L3797)

The two original corpus files are read from `../cases`.
In each, the outer `x.foo()` uses argument 0 and the shadow `x` is initialized from the narrower view of argument 1.
The different-ABI case calls `baz` through ABI `B` while the native diagnostic charges ABI `A` and labels the first outer `foo` call.
The native diagnostic snapshots preserve those original rejections.
Independent KRS queries require the checked calls, the shadow binding's initializer and the receiver's local slot.
KRS charges the resolved narrowed binding site and retains the originating argument slots and ABI declarations. [KRS tracker](../../../../../src/abi.rs#L247)

Renaming only the inner binding to `view` makes both exact sources pass the pinned compiler.
The checked bodies agree after normalizing the display name and fixture module ID.
The name-only change and the resolved receiver identities establish native binding-resolution false positives. [E0049 rule](../../../../../../../../docs/errors/E0049.md)

The required controls admit a real nested narrowing of the same spelling and retain E0049 for two calls on the actual outer view with an intervening shadow scope.
A bounded loop with one direct call site is admitted. Two direct sites in the loop body produce E0049.
The separate investigation found the spelling collision also when the shadow call comes before the later outer call, or occurs inside a loop.
A conditional alias whose value can come from either view is accepted when renamed. Same-handle alias propagation and the treatment of repeated dynamic loop iterations remain language-policy questions.

The native side uses Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The fixture comparison and source-identity queries exercise checker artifacts.

Run from `semantics/starstream-krs` with `KRS` and the pinned `STARSTREAM_NATIVE_ORACLE` configured.

```sh
leaf=typecheck/kink/upstream/diagnostics/abi-values/shadowing
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
"$KRS" kink query --corpus "$leaf" --locked
```
