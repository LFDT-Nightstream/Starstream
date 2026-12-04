# Anonymous tuple payloads in Option and Result match arms

The frozen checker and the KRS checked graph report ordered diagnostic codes, severities, and module identities on identical source.
These sources constrain prelude type arguments through an annotation or a constructor carrying a concrete tuple.
The match checker validates each payload's shape and field types before calculating coverage.
The missing and redundant controls isolate coverage after successful type checks.

The [guest comparison](../../../interpret/kink/match-prelude-tuple-payload/README.md) runs the two accepted sources through both guest entry points.
Generalization of unconstrained pattern bindings and prelude constructors nested inside another constructor are separate scopes.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen completion census module checker.
The adapter verifies its executable SHA-256.
Recheck the frozen input hashes and ordered diagnostics using the native-only verifier.

```sh
bun typecheck/kink/match-prelude-tuple-payload/verify-native.ts
```
