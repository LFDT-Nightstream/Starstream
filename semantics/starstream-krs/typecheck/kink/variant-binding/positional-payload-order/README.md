# Positional variant payload diagnostic order

The authored cases compare the direct KRS checker with the native Starstream checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The historical [variant binding corpus](../FLOW.toml) contains the original checker inputs and ordinary binding controls.

The checker resolves the pattern constructor and arity before unifying the initializer type with the enum.
Once the types agree, a payload binder can report a repeated local name.
An ordinary binding then checks exhaustiveness before checking its continuation.
For positional let-else, the fallback is checked before the variant pattern.

| Compound input | Native diagnostic |
| --- | --- |
| Wrong subject type and duplicate payload names | E0025 |
| Valid subject type and duplicate payload names | E0002 |
| Wrong arity, wrong subject type and duplicate payload names | E0024 |
| Missing constructor or unbound initializer | E0001 |
| Valid pattern on a multivariant enum without an else block | E0057 |
| Falling-through else block and wrong subject type | E0058 |

The prelude controls use an existing local name as the payload binding for `Option::Some` and `Result::Ok`. Both still check the initializer's type before rejecting the binding.
The comparison projects the first diagnostic family from each input function.

Run from `semantics/starstream-krs` with the frozen module checker.

```sh
leaf=typecheck/kink/variant-binding/positional-payload-order
export STARSTREAM_MODULE_CHECK_ORACLE="$PWD/$leaf/.native-check"
bun typecheck/kink/upstream/checked-facts/build-native.ts \
  --revision 583a8b2511f3ada84e9d10e2977b357e8bbc468a \
  typecheck/kink/name-resolution/native-check.rs "$STARSTREAM_MODULE_CHECK_ORACLE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
```
