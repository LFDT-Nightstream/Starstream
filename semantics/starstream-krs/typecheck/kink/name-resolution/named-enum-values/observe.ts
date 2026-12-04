import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

type Bytes = { $hex: string };
type Input = { source: Bytes; entry_path: string; fixture_paths: string[]; fixture_sources: Bytes[] };
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, "main.star");
assert.deepEqual(inputs.fixture_paths, ["defs.star"]);
assert.equal(inputs.fixture_sources.length, 1);

type Target = { role: "event" | "effect"; abi: string; member: string; module?: string };
type Variant = { index: number; member: string };
type Diagnostic = { module: string; code: string; name: string | null };
type Observation =
  | { outcome: "accepted"; targets: Target[]; variants: Variant[] }
  | { outcome: "rejected"; diagnostics: Diagnostic[] };

function collect(tree: unknown, tag: string): unknown[] {
  if (tree === null || typeof tree !== "object") return [];
  if (Array.isArray(tree)) return tree.flatMap(item => collect(item, tag));
  return Object.entries(tree).flatMap(([key, value]) => key === tag ? [value] : collect(value, tag));
}

function loweredEffect({ abi, member }: Pick<Target, "abi" | "member">): Target {
  // The guest effect identity carries component ABI and member spelling.
  return { role: "effect", abi: abi.toLowerCase(), member: member.toLowerCase() };
}

async function native(root: string): Promise<Observation> {
  const executable = Bun.env.STARSTREAM_PINNED_ENUM_IMPORT_ORACLE;
  assert.ok(executable, "Set STARSTREAM_PINNED_ENUM_IMPORT_ORACLE to the frozen-target checker");
  const process = Bun.spawnSync([executable, root], { stdout: "pipe", stderr: "pipe" });
  assert.equal(process.exitCode, 0, process.stderr.toString());
  const answer = JSON.parse(process.stdout.toString()) as Observation;
  if (answer.outcome === "accepted") {
    answer.targets = answer.targets.map(target => target.role === "effect" ? loweredEffect(target) : target);
    answer.variants = answer.variants.map(({ index, member }) => ({ index, member }));
  }
  return answer;
}

async function krs(root: string): Promise<Observation> {
  const workspace = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../.."));
  const [{ loadModuleGraph }, { checkGraph }] = await Promise.all([
    import(join(workspace, "syntax/module-graph.ts")) as Promise<typeof import("../../../../syntax/module-graph")>,
    import(join(workspace, "typecheck/run.ts")) as Promise<typeof import("../../../run")>,
  ]);
  const report = checkGraph(loadModuleGraph(join(root, "main.star")));
  if (report.class === "refused") {
    assert.equal(report.cells.outcome, "rejected");
    type Issue = { name: string };
    type Rejection = { Import?: { module: string; issue: {
      ImportBindingAlreadyDefined?: Issue; TypeAlreadyDefined?: Issue; NamespaceAlreadyDefined?: Issue;
    } }; Body?: { module: string; reason: string } };
    const entries = report.cells.module_diagnostics as Rejection[];
    const diagnostics = entries.map(({ Import, Body }) => {
      if (Import?.issue.ImportBindingAlreadyDefined) {
        return { module: Import.module, code: "E0013", name: Import.issue.ImportBindingAlreadyDefined.name };
      }
      if (Import?.issue.TypeAlreadyDefined) {
        return { module: Import.module, code: "E0012", name: Import.issue.TypeAlreadyDefined.name };
      }
      if (Import?.issue.NamespaceAlreadyDefined) {
        return { module: Import.module, code: "E0063", name: Import.issue.NamespaceAlreadyDefined.name };
      }
      assert.equal(Body?.reason, "unknown-event");
      return { module: Body!.module, code: "E0001", name: null };
    });
    return { outcome: "rejected", diagnostics };
  }

  assert.equal(report.class, "finished");
  assert.equal(report.cells.outcome, "completed");
  type SourceModule = { id: string; program: { Definitions: { definitions: unknown[] } } };
  const graph = report.cells.typed_module_graph as { Modules: { modules: { Linked?: SourceModule; Module?: SourceModule }[] } };
  const entry = graph.Modules.modules.map(({ Linked, Module }) => Linked ?? Module).find(module => module?.id === "main.star");
  assert.ok(entry);
  const script = (collect(entry.program.Definitions.definitions, "Script") as { name: string; body: unknown }[])
    .find(({ name }) => name === "run");
  assert.ok(script);
  const events = collect(script.body, "Emit") as { event: { AbiEvent: { module: string; abi: string; name: string } } }[];
  const effects = collect(script.body, "Raise") as { effect: { Abi: { abi: string; name: string } } }[];
  const targets: Target[] = [
    ...events.map(({ event: { AbiEvent: { module, abi, name } } }) =>
      ({ role: "event" as const, module, abi, member: name })),
    ...effects.map(({ effect: { Abi: { abi, name } } }) => loweredEffect({ abi, member: name })),
  ];
  const variants = (collect(script.body, "Variant") as {
    index: number; ty: { Enum: { variants: { Case: { name: string } }[] } };
  }[]).map(({ index, ty }) => ({ index, member: ty.Enum.variants[index].Case.name }));
  return { outcome: "accepted", targets, variants };
}

const directory = await mkdtemp(join(tmpdir(), "starstream-named-enum-"));
try {
  await Promise.all([
    Bun.write(join(directory, "main.star"), Buffer.from(inputs.source.$hex, "hex")),
    Bun.write(join(directory, "defs.star"), Buffer.from(inputs.fixture_sources[0].$hex, "hex")),
  ]);
  assert.ok(Bun.argv[2] === "--native" || Bun.argv[2] === "--krs");
  const resolution = await (Bun.argv[2] === "--native" ? native(directory) : krs(directory));
  const diagnostic = JSON.stringify(resolution, (_key, value) =>
    value && typeof value === "object" && !Array.isArray(value)
      ? Object.fromEntries(Object.entries(value).sort(([left], [right]) => left.localeCompare(right)))
      : value);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
} finally {
  await rm(directory, { recursive: true, force: true });
}
