import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { readToml } from "../../../kink-evidence";

export const entry = "tail-returns-on-every-path.star";
export const nativeTest = "starstream-to-wasm/tests/return_paths.rs";
export const selector = "tail_returns_on_every_path";

export async function pinnedFixture() {
  const { target } = await readToml<{ target: string }>(join(packageDirectory, "docs/kink-upstream-migration.toml"));
  const result = Bun.spawnSync(["git", "show", `${target}:${nativeTest}`], { cwd: resolve(packageDirectory, "../..") });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const test = result.stdout.toString().split(`fn ${selector}() {`)[1];
  const source = test?.match(/r#"([\s\S]*?)"#/)?.[1];
  const cases = [...(test ?? "").matchAll(/assert_eq!\(call_i64\(&wasm, "([a-z]+)", (\d+)\), (\d+)\);/g)]
    .map(([, name, argument, returned]) => ({ id: `${name}-${argument}`, name, argument: Number(argument), returned: Number(returned) }));
  if (source === undefined || cases.length !== 8) {
    throw new Error("Expected the pinned return-path source and eight assertions");
  }
  return { source, cases };
}
