# Named enum imports with a same-spelling value

The provider exports the enum `Shape` and the ABI event `Shape` under separate binding categories.
It also exports the enum `Signal` and the ABI effect `Signal`.
An import of either spelling binds both declarations under the selected local alias.
The named event case checks the resolved module, ABI and member and confirms that the alias still resolves its enum variant.
The effect case compares the ABI and member spelling carried by the checked effect term.
The native observer also reads the effect's owning module from the checked declaration.

The controls keep enum-only and qualified-module lookup valid and leave the original event spelling unavailable after aliasing.
The collision cases check the order of name registration by placing multiple occupied slots under the same alias.
Type registration wins over value registration with E0012.
Value registration wins over namespace registration with E0013.
An otherwise available type and value still fail on an occupied namespace with E0063.

Build the native observer using the narrow checked-facts compiler builder at the migration target.

```sh
leaf=typecheck/kink/name-resolution/named-enum-values
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$STARSTREAM_PINNED_ENUM_IMPORT_ORACLE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
```
