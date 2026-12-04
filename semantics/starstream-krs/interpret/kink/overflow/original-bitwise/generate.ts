import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { parseExactJson } from "../../../../krs-run";
import { loadModuleGraph, type SourceModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { integerInput } from "../matrix-source";
import { languageType, nativeTest, pinnedCalls, revision } from "./fixture";

const generated = join(import.meta.dir, "generated");
const cases = join(generated, "cases");
const parsed = join(generated, "parsed");
const checked = join(generated, "checked");
const [mode, argument] = Bun.argv.slice(2);
const calls = await pinnedCalls();
const entries = new Map(calls.map(({ entry, path }) => [entry, path]));
if (mode === "--parse" && entries.has(argument)) {
  await Bun.write(join(parsed, `${argument}.json`), JSON.stringify(loadModuleGraph(entries.get(argument)!)));
} else if (mode === undefined || mode === "--reuse-parse") {
  await Promise.all([parsed, checked, cases].map((path) => mkdir(path, { recursive: true })));
  const parse = async (entry: string) => {
    if (mode !== "--reuse-parse") {
      const child = Bun.spawn([process.execPath, import.meta.path, "--parse", entry], {
        stdout: "inherit", stderr: "inherit",
      });
      if (await child.exited !== 0) throw new Error(`Pinned source did not parse: ${entry}`);
    }
    const graph = parseExactJson(await Bun.file(join(parsed, `${entry}.json`)).text()) as SourceModuleGraph;
    const [module, ...extra] = graph.Modules.modules;
    if (!module || !("Module" in module) || module.Module.id !== entry || module.Module.imports.$map.length ||
        extra.length || graph.Modules.entries.join(",") !== entry) {
      throw new Error(`Expected an independent source module: ${entry}`);
    }
    return module;
  };
  const entryIds = [...entries.keys()];
  const modules = [await parse(entryIds[0])];
  for (let index = 1; index < entryIds.length; index += 2) {
    modules.push(...await Promise.all(entryIds.slice(index, index + 2).map(parse)));
  }
  console.log(`Parsed ${modules.length} exact bitwise sources`);
  const result = elaborateGraph({ Modules: { entries: entryIds, modules } }) as {
    Modules: { entries: string[]; modules: { Module?: { id: string } }[] };
  };
  const byModule = new Map(result.Modules.modules.map((module) => [module.Module?.id, module]));
  if (byModule.size !== entries.size || result.Modules.entries.length !== entries.size ||
      entryIds.some((entry) => !byModule.has(entry) || !result.Modules.entries.includes(entry))) {
    throw new Error("Checked graph does not preserve independent bitwise modules");
  }
  for (const entry of entryIds) {
    await Bun.write(join(checked, `${entry}.json`), JSON.stringify({
      Modules: { entries: [entry], modules: [byModule.get(entry)] },
    }));
  }
  for (const row of calls) {
    await mkdir(join(cases, row.selector), { recursive: true });
    const trap = row.result.kind === "trap";
    const value = row.result.kind === "trap" ? undefined : typeof row.result.value === "boolean"
      ? String(row.result.value) : integerInput(row.result.value);
    const guest = trap ? '{ Trapped = { kind = "integer-trap" } }'
      : `{ Returned = { ty = "${languageType(row.resultType)}", value = ${value}, resources = {} } }`;
    await Bun.write(join(cases, `${row.id}.toml`), `[provenance]
found_by = "${nativeTest}::${row.selector}:${row.nativeLine}"
reason = "Pinned ${revision.slice(0, 12)} ${row.overflow} Core ${row.export}(${row.nativeArguments.join(", ")})"

[inputs]
PGM = { "$data-file" = "../../checked/${row.entry}.json" }
ENTRY = "${row.entry}"
CHECK_OVERFLOWS = ${row.checked}
ACTIONS = [{ CallExport = { name = "${row.name}", arguments = [${row.argumentsForKrs.map(integerInput).join(", ")}] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "reason", "guest_outcome"]

[expect.cells]
outcome = "${trap ? "trap" : "completed"}"
reason = ""
guest_outcome = ${guest}
`);
  }
  console.log(`Prepared ${calls.length} exact Core calls on ${entries.size} typed graphs`);
} else {
  throw new Error("Usage: bun generate.ts [--reuse-parse]");
}
