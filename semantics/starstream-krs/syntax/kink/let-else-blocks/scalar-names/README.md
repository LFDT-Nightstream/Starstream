# Scalar-name let-else source syntax

The frozen native parser and the KRS source parser compare the same 35 authored programs. The admission view includes 31 accepted inputs and four malformed inputs. The AST view compares all 31 accepted inputs using the native projection into the KRS term vocabulary.

Sixteen inputs cross `let`, `let mut`, `let pub` and `let pub mut` with inferred and annotated names and with continuing and terminal statements. Two pairs exercise `_` and `_name` with and without an annotation. The remaining accepted inputs cover scalar literals, ordinary name bindings, enum patterns, tuples and a public binding with a private initializer. A separate frozen checker probe accepted the 20 scalar-name and wildcard mode controls and rejected the public binding with a private initializer as E0045.

`LetElseName` and `LetElseNameLast` share `TupleBindingMode` with annotated tuple bindings. `ScalarBindingHead` contains a source identifier or `AnnotatedBindingName` with the source identifier and type. The native parser distinguishes `Pattern::Wildcard` from `Pattern::Name` in `starstream-compiler/src/parser/pattern.rs` lines 16–20 and 78–88 at the recorded pin. The normalized AST carries `Id("_")` for the wildcard and `Id("_name")` for the ordinary name, including under the annotation. A literal `"_"` terminal in the scalar grammar made the pinned KRS scanner choose that token globally under `kk:t432-literal-before-regex`. The existing tuple wildcard then failed to parse because it requires an `Id`. The scalar binder uses the same exact reserved spelling as existing structural binders.

The comparison covers source syntax. Checked scalar bindings must apply that reserved-spelling rule and retain the annotation, visibility, mutability and fallback scope. Modifier-bearing record patterns are a separate grammar case.

Run from `semantics/starstream-krs` with the configured KRS pin and `STARSTREAM_NATIVE_AST_ORACLE` pointed at the AST observer built from the frozen compiler and this projection.

```sh
krs kink emit --corpus syntax/kink/let-else-blocks/scalar-names
krs kink compare --locked --corpus syntax/kink/let-else-blocks/scalar-names
```
