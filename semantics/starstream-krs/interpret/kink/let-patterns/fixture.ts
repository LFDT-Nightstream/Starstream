import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { readToml } from "../../../kink-evidence";

export const nativeTest = "starstream-to-wasm/tests/let_patterns.rs";
const selectors = [
  "destructures_irrefutable_tuple",
  "let_else_runs_only_when_pattern_does_not_match",
  "unit_pattern_matches",
  "integer_literal_patterns_match_narrow_integers",
];
const expected = [1, 2, 1, 4];

export async function pinnedFixtures() {
  const { target } = await readToml<{ target: string }>(join(packageDirectory, "docs/kink-upstream-migration.toml"));
  const result = Bun.spawnSync(["git", "show", `${target}:${nativeTest}`], { cwd: resolve(packageDirectory, "../..") });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const tests = result.stdout.toString().split("#[test]");
  return selectors.map((selector, index) => {
    const test = tests.find((part) => part.trimStart().startsWith(`fn ${selector}() {`));
    const source = test?.match(/r#"([\s\S]*?)"#/)?.[1];
    const cases = [...(test ?? "").matchAll(/assert_eq!\(call_i64\(&wasm, "([a-z0-9-]+)"\), (\d+)\);/g)]
      .map(([, wasmExport, returned]) => ({
        id: wasmExport, name: wasmExport.replaceAll("-", "_"), wasmExport, returned: Number(returned),
      }));
    if (source === undefined || cases.length !== expected[index]) {
      throw new Error(`Expected the pinned source and ${expected[index]} assertions for ${selector}`);
    }
    return { entry: selector.replaceAll("_", "-") + ".star", selector, source, cases };
  });
}
