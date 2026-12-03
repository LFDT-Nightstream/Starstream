# KRS run reports three defined states for a unit enum with one final search result

`krs run` exits with `krs::exec::result` when checking a function that exhaustively matches its only enum variant.
`krs search --mode final` exhausts the same input and returns one completed state with a typed module graph.
Does `run` count additional blocked or intermediate states here, and should it classify them separately from the completed result?

## Reproducer

KRS commit `69d19e5b4ad58098c3338947be32229ab6a20e2c`, as pinned in the Starstream KRS workspace.
The tested binary identified itself as `0.8.0+src.af61941028fb3cb16cbd4cf84c0d07c2` in the KINK report, with executable SHA-256 `d01699e27862905fca42687dc992553dbc3c915fa4080a7e61fea5341d0c2f53`.
The run used the no-Z3 profile on `aarch64-apple-darwin` with `rustc 1.99.1 (58cf8f9c3 2026-10-13)`.
The reproducer uses the ordinary `semantics/starstream-krs/Cargo.toml` workspace manifest and its `starstream-typecheck` `graph` facet. Run the following from `semantics/starstream-krs`, with the pin's `krs` CLI available. [Workspace manifest](../Cargo.toml) · [Checker facet](../typecheck/Cargo.toml)

```sh
export KRS="${KRS:-krs}"
export STARSTREAM_UNIT_ENUM_REPRO=$(mktemp -d)

cat > "$STARSTREAM_UNIT_ENUM_REPRO/main.star" <<'STAR'
enum E { Empty }
fn run(value: E) -> i64 { match value { E::Empty => { 0 } } }
STAR

bun --eval '
import { loadWorkspaceGraph } from "./syntax/module-graph";
const directory = process.env.STARSTREAM_UNIT_ENUM_REPRO;
const { Modules } = loadWorkspaceGraph(directory);
const str = (value) => typeof value === "string" ? { $string: value } : value;
const graph = {
  entries: Modules.entries.map(str),
  modules: Modules.modules.map(({ Module }) => ({
    Module: {
      ...Module,
      imports: { $map: Module.imports.$map.map(([path, target]) => [str(path), str(target)]) },
    },
  })),
};
await Bun.write(directory + "/case.json", JSON.stringify({ inputs: { PGM: { Modules: graph } } }, null, 2));
'

"$KRS" run --manifest-path Cargo.toml --package starstream-typecheck --definition graph \
  --case "$STARSTREAM_UNIT_ENUM_REPRO/case.json" --trace --output end

"$KRS" search --manifest-path Cargo.toml --package starstream-typecheck --definition graph \
  --case "$STARSTREAM_UNIT_ENUM_REPRO/case.json" --mode final --output json \
  > "$STARSTREAM_UNIT_ENUM_REPRO/search.json"

bun --eval '
const { search } = await Bun.file(process.env.STARSTREAM_UNIT_ENUM_REPRO + "/search.json").json();
console.log("complete", search.complete, "solutions", search.solutions.length);
for (const { depth, state: { term: { args } } } of search.solutions) {
  const cell = (name) => args.find((term) => term.label.name === name)?.args[0];
  console.log("depth", depth, "outcome", cell("<outcome>")?.token,
    "artifact", cell("<typedModuleGraph>")?.label.name);
}
'
```

The generated input file had SHA-256 `42175771be0b0506acfb4da4ee1006e42cece9ae88fce53ca8cda1cc4e71cc47`.
`run` exited 2 and reported:

```text
error[krs::exec::result]: internal error (a KRS bug): a run must end in exactly one state; the backend returned 3 defined states
```

`search` exited 0 and reported:

```text
complete true solutions 1
depth 11 outcome "completed" artifact checkedGraphModules
```

The graph contains the checked helper `run` with a single variant arm.
Repeating search with `--mode all --depth 14 --trace` shows a single state at each depth from 0 through 11, ending with the same completed graph.
The expected result is a typed graph from `run` when there is exactly one completed result, or a diagnostic that identifies which alternate states prevent single-result execution.

The same fault affects the pinned `starstream-typecheck:main` definition on the four Option algorithm witnesses.
The accepted sources report three defined states, and the non-exhaustive and redundant-arm sources report two.
Exhaustive final search reaches one completed or refused state per source, which the scoped differential comparison checks against the native result. [Option witnesses](../typecheck/kink/option-search/README.md)
