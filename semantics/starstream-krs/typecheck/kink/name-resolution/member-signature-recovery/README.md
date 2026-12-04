# Module recovery after a resource member signature error

Each original fixture pairs the same importing contract with a different declaration of `Counter`.
The contract imports `before`, `after`, and `Counter`, then calls the healthy `kept` constructor and reads `value`.
The required comparison checks ordered diagnostic codes and their owning modules against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The three original negative cases keep their pinned native snapshots.

| Member | Ordered diagnostic observations |
| --- | --- |
| Valid public method | Empty |
| Constructor with an unknown parameter type | Helper `E0011`, then importer `E0017` |
| Public method with an unknown parameter type | Helper `E0011`, then importer `E0037` |
| ABI implementation method with an unknown parameter type | Helper `E0011` |

Public signatures resolve before the nominal type is published.
A public signature error leaves the neighboring declarations available and withholds the resource type.
Constructors resolve against the scope containing that type.
Their namespace is published as a unit after successful signature resolution.
A constructor signature error leaves the nominal type, the resolved public methods, and the neighboring declarations available. [Native registration](../../../../../../starstream-compiler/src/typecheck/infer.rs) · [KRS registration](../../../src/resource_scope.rs)

`public-neighbors` uses the original public-error helper and imports only `before` and `after`.
`constructor-type` uses the original constructor-error helper and also imports the nominal type under an alias for a parameter and result annotation.
Both importing scripts use their two healthy functions before reaching an unrelated unbound-name sentinel, giving helper `E0011` followed by importer `E0001`.
With clean importing bodies, the pinned native checker terminates at its unused typed-definition assertion for these helpers.
The `valid-namespace` and `constructor-namespace` controls select the same constructor through a path namespace and distinguish a published namespace from an absent one.
The ABI implementation fixture continues to exercise body checking after a successfully registered resource.

Run from `semantics/starstream-krs` with the pinned KRS executable in `KRS`.

```sh
leaf=typecheck/kink/name-resolution/member-signature-recovery
scratch=$(mktemp -d)
export STARSTREAM_MODULE_CHECK_ORACLE="$scratch/module-check"
bun typecheck/kink/upstream/checked-facts/build-native.ts --revision 583a8b2511f3ada84e9d10e2977b357e8bbc468a "$leaf/../native-check.rs" "$STARSTREAM_MODULE_CHECK_ORACLE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
```
