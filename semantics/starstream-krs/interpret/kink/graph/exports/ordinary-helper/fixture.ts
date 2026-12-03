import { resolve } from "node:path";

export const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const nativeTest = "starstream-to-wasm/tests/multifile.rs::entry_imports_helper_and_compiles";
export const entry = "main.star";
const directory = "starstream-to-wasm/tests/multifile/entry_imports_helper";
const files = [entry, "helpers/math.star"];
export const actions = [
  { id: "run-export", name: "run", arguments: [] },
  { id: "ordinary-add-is-private", name: "add", arguments: [2, 40] },
] as const;

export function pinnedFixture() {
  const repository = resolve(import.meta.dir, "../../../../../..");
  return files.map((file) => {
    const source = Bun.spawnSync(["git", "show", `${revision}:${directory}/${file}`], { cwd: repository });
    if (source.exitCode !== 0) throw new Error(source.stderr.toString());
    return [file, source.stdout] as const;
  });
}
