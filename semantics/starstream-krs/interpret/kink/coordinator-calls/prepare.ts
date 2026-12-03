import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { cases, fixtureDigest, readFixtures, revision, sourceTest } from "./fixtures";
import { project, type CheckedGraph, type GuestEnd } from "./project";

const workspace = resolve(Bun.env.STARSTREAM_KRS_WORKSPACE ?? packageDirectory);
const directory = join(import.meta.dir, "fixtures");
const sources = readFixtures();
for (const [name, original] of sources) {
  const bytes = Buffer.from(await Bun.file(join(directory, name)).arrayBuffer());
  if (!bytes.equals(original)) throw new Error(`Expected exact pinned workspace bytes for ${name}`);
}

async function definition(packageName: string, facet: string) {
  const work = await mkdtemp(join(tmpdir(), "starstream-coordinator-definition-"));
  try {
    const result = Bun.spawnSync([Bun.env.KRS ?? "krs", "emit-k", "--package", packageName,
      "--definition", facet, "--output", work], { cwd: workspace, stderr: "pipe", stdout: "pipe" });
    if (result.exitCode !== 0) throw new Error(result.stderr.toString());
    const bytes = await Bun.file(join(work, "definition.k")).arrayBuffer();
    return { package: packageName, facet, sha256: new Bun.CryptoHasher("sha256").update(bytes).digest("hex") };
  } finally {
    await rm(work, { recursive: true, force: true });
  }
}

const definitions = [
  await definition("starstream-syntax", "parse"),
  await definition("starstream-typecheck", "graph"),
  await definition("starstream-interpret", "run"),
];
const { loadWorkspaceGraph } = await import(join(workspace, "syntax/module-graph.ts")) as typeof import("../../../syntax/module-graph");
const { checkGraph } = await import(join(workspace, "typecheck/run.ts")) as typeof import("../../../typecheck/run");
const { interpretProgram } = await import(join(workspace, "interpret/run.ts")) as typeof import("../../run");
const check = checkGraph(loadWorkspaceGraph(directory));
if (check.class !== "finished" || check.cells.outcome !== "completed") {
  throw new Error(`Coordinator workspace check ended with ${check.reason ?? check.cells.reason ?? check.class}`);
}
const checked = check.cells.typed_module_graph as CheckedGraph;
const captures = cases.map(({ id, selector, invocations }) => ({
  id,
  selector,
  invocations,
  guest: invocations.map((action) => {
    const { entry, name, arguments: args } = action;
    const end = interpretProgram(checked, [{ CallExport: { name, arguments: args } }], entry) as GuestEnd;
    project(checked, action, end);
    return end;
  }),
}));
await Bun.write(join(import.meta.dir, "generated", "workspace.json"), JSON.stringify({
  pinned_revision: revision,
  source_test: sourceTest,
  workspace_source_sha256: fixtureDigest(sources),
  definitions,
  checked,
  captures,
}) + "\n");
console.log(`Prepared ${captures.flatMap(({ guest }) => guest).length} coordinator executions`);
