# Component export spelling

The case uses the existing source with `fooBar` and `foo_bar`.
The Bun preparation step checks the source through the normal checked graph and supplies that module's real checked program to the typed observer.
The observer uses the shared `ComponentName` rules and keeps both declaration identities.
The KRS implementation verifies the current checked program against the generated input.
The required peer compares the complete function-export spelling multiset, including the two occurrences of `foo-bar`.
The query checks the two distinct coordinator identities in the typed candidate list. [Original source](../../../typecheck/diagnostics-kink/cases/component/duplicate-export-name.star)

The native side uses the pinned export probe if available, or the existing native oracle's raw core export listing.
It reads the raw export names before component encoding.
The existing native diagnostic snapshot records the later component metadata failure, with no source labels.
The companion planner attributes name collisions to checked declarations. Their source byte ranges remain open. [Interface plan](interface-plan/README.md) [Native refusal](../../../typecheck/diagnostics-kink/snapshots/diagnostics/component/duplicate-export-name.json)

Run from `semantics/starstream-krs` with `KRS` set to the configured executable.
Set `STARSTREAM_NATIVE_EXPORT_COLLISION_ORACLE` to the existing pinned probe, or `STARSTREAM_NATIVE_ORACLE` to the regular native oracle built against the reference revision.
The observer is the typed-ast package’s `component-exports` facet.

```sh
leaf=typed-ast/kink/component-exports
bun "$leaf/prepare.ts" --check
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --lock "$leaf/kink.lock" --locked --no-explain
```

To repin, rerun `bun "$leaf/prepare.ts"` from the Starstream KRS workspace.
Select the native oracle built against the new reference revision and run `krs kink emit` with the same package and corpus arguments.
Run the compare and query commands without `--locked` to refresh their receipts, then replay both with `--locked`.
