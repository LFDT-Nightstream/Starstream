# Checked storage disclosure

The two original checker fixtures place disclosure at different points. One discloses a private local at the storage write. The other initializes a public local with a disclosed value and writes the same local directly. The checked facts compare parameter and field types, the disclosure expression, and the storage write's operand.

The projection observes the validated write and expression structure. The native snapshot also records the source-level `pub` declaration. Warning aggregation has a separate obligation.

```sh
bun typecheck/kink/upstream/checked-facts/build-native.ts
bun progress.ts run typecheck typecheck/kink/upstream/checked-facts/storage-disclosure compare --locked --jobs 1
```
