# Qualified variant and modified record bindings

The KINK corpus compares frozen native and KRS parser admission on 52 authored inputs and normalized ASTs on the 46 admitted inputs.
The six rejected inputs cover malformed qualifiers, names, annotations, fields and statement delimiters.

The bare variant matrix crosses four qualifier modes, two annotation modes and two statement positions.
It includes `Choice::Missing` and independent controls for `Option::None`, a multipart qualified name and a variant with a payload.
The six record controls cross three modifier combinations and two positions without a fallback.
Other controls cover named variants with tuple and record payloads, an empty record pattern, a renamed record field with a trailing comma, and existing literal, wildcard and product AST shapes.

The existing annotated and modified fallback terms take `DestructuringPattern`, which contains `QualifiedName` and `StructuredBindingPattern`.
The existing modifier-only product terms without a fallback take `StructuredBindingPattern`.
Term names and fields preserve the qualifier, annotation, pattern, initializer, fallback and continuation.
Fifteen neighboring normalized ASTs were byte-identical across the previous and widened KRS grammar.

Direct native checker probes accept all sixteen bare unit variant matrix cases and all six modified ordinary record controls.
Native checking separately rejects a bare named variant with a payload as E0025, a public binding with a private initializer as E0045, and modified refutable tuple and record variants without a fallback as E0057.
The canonical checker handoff needs to resolve the qualified variant before checking the unit case, preserving the annotation and visibility context.
Modifier-only products without a fallback need to route record, named tuple and anonymous tuple shapes through the existing binding and refutability checks.

Bare qualified bindings without a fallback and modified scalar literal patterns remain separate parser gaps.
Scoped probes for plain, modified and annotated bare qualified bindings without a fallback and one modified integer literal with fallback are admitted by the frozen native parser and refused by KRS.

Run from `semantics/starstream-krs` with the configured KRS pin and `STARSTREAM_NATIVE_AST_ORACLE` pointed at the AST observer built from the frozen compiler and this projection.

```sh
krs kink emit --corpus syntax/kink/structured-binding-modes
krs kink compare --locked --corpus syntax/kink/structured-binding-modes
```
