# Annotated named binding patterns

The ordinary checker consumes the widened source term for an annotated structured binding. It resolves the annotation, checks the initializer against it, and checks disclosure before constraining the pattern. The resolved pattern controls the record layout or enum constructor selected by the binding. Enum types remain structurally compatible by variant names, order, and payload types.

Records and enum record payloads reuse the same field label validation. A record initializer is saved once, and identifier bindings read the selected declaration-order field indices from that slot. Enum patterns use the existing variant binding artifact. Both paths carry the public and mutable mode into the fresh binding slots so the continuation checks writes and disclosure in the same scope.

The required view compares 16 unchanged source requests with native Starstream at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. It covers the original unannotated refutable variant, an annotated anonymous tuple, annotated standalone records, positional enum payloads, and enum record payloads. The negative cases check field labels and completeness, disclosure, immutability, refutability and annotation mismatch precedence. The compatible enum case uses two distinct declarations with identical shapes.

Recursive binding-only patterns still need the existing flat-binding restriction resolved with a recursive irrefutability judgment. The pinned native checker accepts a nested single-variant constructor pattern. It also distinguishes structural mismatches in nested enum payload types from outer tag-layout mismatches. The annotation cohort compares the supported first-stage rejections and leaves those separate cases open.

The focused mutation campaign killed both edits. The record and positional enum witnesses caught removal of field mutability. The reordered record witness also caught reading the first declared field for every binding. The targeted run selects two programs and leaves the comparison lock alone.

Run from `semantics/starstream-krs` against the pinned native module checker or the normal native oracle.

```sh
krs kink compare --package starstream-typecheck --definition main --corpus typecheck/kink/annotated-named-bindings --jobs 3 --locked
krs kink run --package starstream-typecheck --definition main --corpus typecheck/kink/annotated-named-bindings --full --program record-reordered-public-mutable --program variant-positional-public-mutable --compile-workers 2 --jobs 2
```
