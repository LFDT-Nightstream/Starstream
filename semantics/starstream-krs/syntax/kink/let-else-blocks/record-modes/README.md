# Qualified and annotated record let-else source syntax

The frozen native parser and the KRS source parser compare the same 39 authored programs.
The admission view covers 34 accepted sources and five malformed neighbors.
The AST view compares all 34 accepted sources after projecting the native AST into the KRS term vocabulary.

Sixteen ordinary record bindings cross the four qualifier modes with inferred and explicit types in terminal and continuing statements.
The cohort includes renamed and nested fields, a trailing comma, empty braces, ordinary bindings without a fallback, and qualified enum record and positional patterns.
Plain record, tuple, enum, scalar and wildcard controls exercise the adjacent source shapes.
The frozen native grammar parses optional `pub`, optional `mut`, one pattern, an optional annotation and a braced fallback in `starstream-compiler/src/parser/statement.rs` lines 37–61 at the recorded pin.

The annotated and modified let-else product terms use `StructuredBindingPattern`, as annotated bindings without a fallback already do.
This sort covers anonymous tuples, named tuples and records.
The annotation, qualifier mode, fallback block and continuation keep their existing fields.
Plain unannotated record let-else still projects to `LetElseDestructure`.

A separate native checking probe accepts the sixteen ordinary record mode combinations.
It rejects the empty pattern over a nonempty record as E0020, a public binding with a private initializer as E0045, and the nested record with a field declared before its type as E0011.
All three remain valid parser controls.
The checker handoff needs pattern-shape dispatch before its current tuple-specific planners.
Qualified bare enum patterns with a modifier or annotation and unannotated modifier-bearing records without a fallback are separate grammar gaps.
Probes for those three forms parse at the frozen native pin and fail in the current KRS parser.

Run from `semantics/starstream-krs` with the configured KRS pin and `STARSTREAM_NATIVE_AST_ORACLE` pointed at the AST observer built from the frozen compiler and this projection.

```sh
krs kink emit --corpus syntax/kink/let-else-blocks/record-modes
krs kink compare --locked --corpus syntax/kink/let-else-blocks/record-modes
```
