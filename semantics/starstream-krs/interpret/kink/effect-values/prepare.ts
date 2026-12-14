import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { interpretProgram } from "../../run";
import { packageDirectory } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../../typecheck/run";
import { readFixtures, revision, test } from "./fixtures";

const generated = join(import.meta.dir, "generated");
const sha256 = (input: string | ArrayBuffer) => new Bun.CryptoHasher("sha256").update(input).digest("hex");

async function definition(packageName: string, facet: string) {
  const work = await mkdtemp(join(tmpdir(), "starstream-effect-values-definition-"));
  try {
    const built = Bun.spawnSync([Bun.env.KRS ?? "krs", "emit-k", "--package", packageName,
      "--definition", facet, "--output", work], { cwd: packageDirectory, stdout: "pipe", stderr: "pipe" });
    if (built.exitCode !== 0) throw new Error(built.stderr.toString());
    const digest = sha256(await Bun.file(join(work, "definition.k")).arrayBuffer());
    console.log(`Prepared definition ${packageName}:${facet}`);
    return { package: packageName, facet, sha256: digest };
  } finally {
    await rm(work, { recursive: true, force: true });
  }
}

async function prepare(id: string) {
  const fixture = readFixtures().find((item) => item.id === id);
  if (fixture === undefined) throw new Error(`Unknown effect values fixture ${id}`);
  const entry = `${id}.star`;
  const source = join(import.meta.dir, "cases", entry);
  const definitions = await Bun.file(join(generated, "definitions.json")).text();
  const checkpoint = sha256(definitions);
  await Bun.write(join(generated, `${checkpoint}.definitions.json`), definitions);
  const sourceBytes = await Bun.file(source).arrayBuffer();
  if (sha256(sourceBytes) !== sha256(fixture.source)) throw new Error(`Source bytes differ from the fixture: ${entry}`);

  const checked = checkGraph(loadModuleGraph(source));
  if (checked.class !== "finished" || checked.cells.outcome !== "completed" || checked.cells.typed_module_graph === undefined) {
    throw new Error(`Checked graph unavailable for ${id} (${checked.reason ?? JSON.stringify(checked.cells.reason) ?? checked.class})`);
  }
  const program = checked.cells.typed_module_graph;
  const executed = interpretProgram(program, [{ CallExport: { name: "main", arguments: [] } }], entry);
  if (executed.class !== "finished" || executed.cells.outcome !== "completed" || executed.cells.guest_outcome === undefined) {
    throw new Error(`Guest result unavailable for ${id} (${executed.reason ?? JSON.stringify(executed.cells.guest_outcome) ?? executed.class})`);
  }
  await Bun.write(join(generated, `${id}.json`), JSON.stringify({
    id,
    pinned: { revision, test, selector: fixture.selector },
    source_sha256: sha256(sourceBytes),
    checkpoint,
    program,
    guest_outcome: executed.cells.guest_outcome,
    guest: executed.cells.guest,
  }) + "\n");
  console.log(`Prepared ${id}`);
}

async function runCase(id: string) {
  const child = Bun.spawn([process.execPath, import.meta.path, "--case", id], {
    stdout: "inherit",
    stderr: "inherit",
    env: {
      ...Bun.env,
      // The sandbox may bar KRS from writing its default per-user cache.
      KRS_STAGE_CACHE_DIR: Bun.env.KRS_STAGE_CACHE_DIR ?? join(tmpdir(), "starstream-krs-compiled-stages"),
    },
  });
  const status = await child.exited;
  if (status !== 0) throw new Error(`Effect values preparation failed for ${id} (${status})`);
}

const [, , option, id] = Bun.argv;
if (option === "--case" && id) {
  if (Bun.env.KRS_STAGE_CACHE_DIR === undefined) await runCase(id);
  else await prepare(id);
} else if (option === undefined) {
  await mkdir(generated, { recursive: true });
  const definitions = [
    await definition("starstream-syntax", "parse"),
    await definition("starstream-typecheck", "graph"),
    await definition("starstream-interpret", "run"),
  ];
  const receipt = JSON.stringify({ revision, definitions });
  await Bun.write(join(generated, "definitions.json"), receipt);
  const [first, ...rest] = readFixtures().map((fixture) => fixture.id);
  const batches = [[first]];
  for (let index = 0; index < rest.length; index += 2) batches.push(rest.slice(index, index + 2));
  const failures = [];
  for (const ids of batches) {
    const results = await Promise.allSettled(ids.map((id) => runCase(id)));
    failures.push(...results.flatMap((result) => result.status === "rejected" ? [result.reason] : []));
  }
  if (failures.length) throw new AggregateError(failures, "Effect values preparation did not finish");
} else {
  throw new Error("Expected no arguments");
}
