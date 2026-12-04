# Annotated and modified structured let-else diagnostics

This corpus compares the source-fed KRS module checker with the native module checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The required check compares the ordered module, code, and severity of the diagnostics.
The positive cases assert a completed checked module graph and an empty diagnostic list.

| Control | Expected checked result |
| --- | --- |
| Annotated and modified record and positional variants | Admission with the declared binding mode. |
| Anonymous tuple with incompatible and unknown annotations | The existing E0008 and E0011 outcomes. |
| Annotated terminal ordinary record binding | Admission without a following expression. |
| Empty record pattern and empty record type | Admission. |
| Empty pattern for a nonempty record | Missing field, E0020. |
| Assignment to a field binding without `mut` | Immutable assignment, E0004. |
| Type mismatch, private initializer, and nondiverging fallback | The initializer type mismatch comes first, E0003. |
| Private initializer and nondiverging fallback | The public binding requires disclosure before the fallback is checked, E0045. |
| Nondiverging fallback and Boolean pattern against an integer field | The fallback error comes first, E0058. |

The ordinary record subjects use the existing checked field names and declaration indexes.
Visibility and mutability apply to the introduced names in the success arm.
The fallback is checked in the scope before the pattern bindings.
Nested ordinary records and literal payload fields in enum-record patterns have separate representation requirements.

From `semantics/starstream-krs`, set `STARSTREAM_MODULE_CHECK_ORACLE` to the module checker attested by the frozen native completion census.
The observer verifies its SHA-256 before comparing exact fixture bytes.

```sh
"$KRS" kink compare --corpus typecheck/kink/structured-let-else-modes --jobs 2 --locked
```

The [guest corpus](../../../interpret/kink/structured-let-else-modes/README.md) compares execution for inhabited record and variant shapes.
