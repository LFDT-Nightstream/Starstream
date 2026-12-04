# Flat parameter budget for component script exports

The `script-abi` definition consumes the selected contract's checked module graph.
It counts the flat parameters of script exports in reachable source modules, including helper modules without their own contract entry.
It implements the pinned Starstream wrapper's direct-parameter limit of 16.
Unit contributes zero slots, scalars and handles contribute one, products sum their fields, and a variant adds one discriminant to its widest payload.
[Pinned wrapper](../../../../../starstream-to-wasm/src/lib.rs#L724)

| Source | Native and KRS observation |
| --- | --- |
| Original `multifile/helper_codegen_error` | Both checkers accept the workspace. ABI validation rejects the 17-slot script `wide` at bytes `[37, 41)` in `helpers/wide.star`. |
| `flat-budget.star` | The script's Unit parameter contributes zero slots. The 16-slot export passes, and the private 17-slot helper does not enter the export check. |
| `wide-variant.star` | The single parameter consumes 17 slots because the widest record payload consumes 16 and the discriminant adds one. |

The native observer calls `compile_contract` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Both peers verify the original source bytes at that revision.
The typed parser records the identifier occurrence of each script. The KRS observer resolves the ABI diagnostic by module and declaration name.
The peer compares the rejection family, module, declaration and half-open UTF-8 range. [Comparison](kink.lock)
The direct budget corpus checks the flat count and the boundary admission against the typed artifact.

Run from `semantics/starstream-krs` with the pinned KRS executable.

```sh
leaf=emit-wasm/kink/script-abi
scratch=$(mktemp -d)
(cd ../.. && cargo build --locked --manifest-path semantics/starstream-krs/syntax/provenance/Cargo.toml --target-dir "$scratch/build")
"$KRS" emit-k --package starstream-syntax --definition parse --ir --output "$scratch/parse"
export STARSTREAM_KRS_LOCATED_PARSER="$scratch/build/debug/starstream-located-parser"
export STARSTREAM_KRS_PARSE_IR="$scratch/parse/definition-ir.json"
bun typecheck/kink/upstream/checked-facts/build-native.ts --codegen "$leaf/native.rs" "$leaf/.native-oracle"
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run emit-wasm "$leaf" compare --locked

bun "$leaf/budget/generate.ts"
"$KRS" kink emit --corpus "$leaf/budget"
bun progress.ts run emit-wasm "$leaf/budget" query --full --locked
bun progress.ts run emit-wasm "$leaf/budget" run --jobs 2 --compile-workers 1 --locked
bun progress.ts run emit-wasm "$leaf/budget" coverage --tier 1
```
