import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";

const repoRoot = resolve(import.meta.dir, "../../../../..");
const casesDir = join(import.meta.dir, "cases");

type Fixture = {
  id: string;
  source: string;
  entry_path: string;
  workspace: boolean;
  fixture_paths: string[];
  fixture_sources: string[];
};

const fixtures: Fixture[] = [
  {
    id: "helper_codegen_error",
    source: "starstream-to-wasm/tests/multifile/helper_codegen_error/main.star",
    entry_path: "main.star",
    workspace: true,
    fixture_paths: ["helpers/wide.star"],
    fixture_sources: ["starstream-to-wasm/tests/multifile/helper_codegen_error/helpers/wide.star"],
  },
  {
    id: "flat-budget-boundary",
    source: "semantics/starstream-krs/emit-wasm/kink/script-abi/fixtures/flat-budget.star",
    entry_path: "flat-budget.star",
    workspace: false,
    fixture_paths: [],
    fixture_sources: [],
  },
  {
    id: "wide-variant",
    source: "semantics/starstream-krs/emit-wasm/kink/script-abi/fixtures/wide-variant.star",
    entry_path: "wide-variant.star",
    workspace: true,
    fixture_paths: ["one.star"],
    fixture_sources: ["semantics/starstream-krs/emit-wasm/kink/script-abi/fixtures/one.star"],
  },
];

const bytes = async (rel: string) => ({
  $hex: Buffer.from(await Bun.file(resolve(repoRoot, rel)).arrayBuffer()).toString("hex"),
});

await mkdir(casesDir, { recursive: true });
for (const fixture of fixtures) {
  const graph = await loadFixtureGraph({
    entry_path: fixture.entry_path,
    workspace: fixture.workspace,
    source: await bytes(fixture.source),
    fixture_paths: fixture.fixture_paths,
    fixture_sources: await Promise.all(fixture.fixture_sources.map(bytes)),
  });
  await Bun.write(
    join(casesDir, `${fixture.id}.checked.json`),
    JSON.stringify(elaborateGraph(graph), null, 2) + "\n",
  );
}
