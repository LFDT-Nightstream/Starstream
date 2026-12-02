# Event call keywords

These controls exercise what happens after call target lookup. The checker resolves the lexical name before looking in the event declarations. It then validates whether the target is callable and whether the call needs a keyword. A value parameter with the same name as an event binds to the parameter.

| Cases | Pinned native observation |
| --- | --- |
| `ordinary-as-emit` and `ordinary-as-emit-nullary` | `E0038`, since calling an ordinary function requires no keyword |
| `event-without-emit` and `event-without-emit-nullary` | `E0039`, since an event call requires `emit` |
| `event-parameter-shadow` | `E0029`, since the visible value parameter is not callable |
| `effect-as-emit`, `effect-as-emit-with-argument`, `event-with-runtime`, and `event-with-raise` | `E0040`, since the keyword differs from the callable kind |
| `unknown-ordinary-call` | `E0001` for a call to an unbound name |
| `event-with-emit-nullary` | Accepted by the type checker |

The comparison pairs the [pinned native checker](../native.rs) with the ordinary KRS checked-graph endpoint. It compares checker acceptance or the diagnostic code category. The four [original upstream observations](../README.md) keep a separate lock.

From `semantics/starstream-krs`, with the pinned dependencies cached and `krs` on the path or set through `KRS`:

```sh
bun typecheck/kink/upstream/checked-events/build-native.ts
bun progress.ts run typecheck typecheck/kink/upstream/checked-events/call-keywords compare --locked --jobs 1
```
