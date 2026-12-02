import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { parseExactJson } from "../../../../krs-run";
import { loadModuleGraph, type SourceModuleGraph } from "../../../../syntax/module-graph";
import { checkGraph } from "../../../../typecheck/run";
import { integerInput, nativeTest, revision } from "../matrix-source";
import { pinnedCases } from "./fixture";

const generated = join(import.meta.dir, "generated");
const sources = join(generated, "source");
const parsed = join(generated, "parsed");
const checked = join(generated, "checked");
const cases = join(generated, "cases");

const [, , operation, entry] = Bun.argv;
if (operation === "--parse" && entry && /^[a-z0-9-]+\.star$/.test(entry)) {
  const graph = loadModuleGraph(join(sources, entry));
  await Bun.write(join(parsed, `${entry}.json`), JSON.stringify(graph));
} else if (operation === undefined || operation === "--reuse-parse") {
  const plans = await pinnedCases();
  const byEntry = Map.groupBy(plans, ({ entry }) => entry);
  await Promise.all([sources, parsed, checked, cases].map((path) => mkdir(path, { recursive: true })));
  for (const [entry, rows] of byEntry) {
    const source = rows[0].source;
    if (rows.some((row) => row.source !== source)) throw new Error(`Several original sources share ${entry}`);
    const file = Bun.file(join(sources, entry));
    if (operation === "--reuse-parse") {
      if (await file.text() !== source) throw new Error(`Cached source differs from the original: ${entry}`);
    } else {
      await Bun.write(file, source);
    }
  }

  const entries = [...byEntry.keys()];
  const parse = async (entry: string) => {
    if (operation !== "--reuse-parse") {
      const child = Bun.spawn([process.execPath, import.meta.path, "--parse", entry], {
        stdout: "inherit", stderr: "inherit",
      });
      if (await child.exited !== 0) throw new Error(`Pinned source did not parse: ${entry}`);
    }
    const graph = parseExactJson(await Bun.file(join(parsed, `${entry}.json`)).text()) as SourceModuleGraph;
    const [module, ...extra] = graph.Modules.modules;
    if (!module || !("Module" in module) || module.Module.id !== entry ||
        module.Module.imports.$map.length || extra.length || graph.Modules.entries.join(",") !== entry) {
      throw new Error(`Expected a single original source with no imports: ${entry}`);
    }
    return module;
  };

  // Warm the one parser definition first, then reuse it from two workers.
  const modules = [await parse(entries[0])];
  for (let index = 1; index < entries.length; index += 2) {
    modules.push(...await Promise.all(entries.slice(index, index + 2).map(parse)));
  }
  console.log(`Parsed ${modules.length} exact overflow sources`);
  const result = checkGraph({ Modules: { entries, modules } });
  if (result.class !== "finished" || result.cells.outcome !== "completed") {
    throw new Error(`The disjoint source graph did not check (${result.reason ?? result.cells.reason ?? result.class})`);
  }
  const graph = result.cells.typed_module_graph as { Modules: { entries: string[]; modules: { Module?: { id: string } }[] } };
  const byModule = new Map(graph.Modules.modules.map((module) => [module.Module?.id, module]));
  if (byModule.size !== entries.length || graph.Modules.entries.length !== entries.length ||
      entries.some((entry) => !byModule.has(entry) || !graph.Modules.entries.includes(entry))) {
    throw new Error("Checked graph does not match the independent source entries");
  }
  for (const [entry, rows] of byEntry) {
    // Each original file is an independent contract with no imports.
    await Bun.write(join(checked, `${entry}.json`), JSON.stringify({
      Modules: { entries: [entry], modules: [byModule.get(entry)] },
    }));
    const directory = join(cases, rows[0].directory);
    await mkdir(directory, { recursive: true });
    for (const { selector, width, id, call } of rows) {
      const name = call.export.replaceAll("-", "_");
      const trap = call.expected.kind === "trap";
      const guest = trap ? '{ Trapped = { kind = "integer-trap" } }'
        : call.expected.value === undefined ? undefined
        : `{ Returned = { ty = "${width.toUpperCase()}", value = ${integerInput(call.expected.value)}, resources = {} } }`;
      await Bun.write(join(directory, `${id}.toml`), `[provenance]
found_by = "${nativeTest}::${selector}"
reason = "Pinned ${revision.slice(0, 12)} checked call ${call.export}(${call.arguments.join(", ")})"

[inputs]
PGM = { "$data-file" = "../../checked/${entry}.json" }
ENTRY = "${entry}"
CHECK_OVERFLOWS = true
ACTIONS = [{ CallExport = { name = "${name}", arguments = [${call.arguments.map(integerInput).join(", ")}] } }]

[expect]
halt = "stuck"
class = "finished"
compare = [${guest ? '"outcome", "guest_outcome"' : '"outcome"'}]

[expect.cells]
outcome = "${trap ? "trap" : "completed"}"${guest ? `\nguest_outcome = ${guest}` : ""}
`);
    }
  }

  const inventory = [...Map.groupBy(plans, ({ selector }) => selector)].map(([selector, rows]) => {
    const entries = new Map(rows.map(({ entry, directory }) => [entry, `generated/cases/${directory}`]));
    const aliases = new Map(rows.flatMap(({ legacyExport, call }) => {
      const original = call.export.replaceAll("-", "_");
      return original === legacyExport ? [] : [[legacyExport, original] as const];
    }));
    const inline = (values: Map<string, string>) => `{ ${[...values].map(([name, data]) =>
      `${JSON.stringify(name)} = ${JSON.stringify(data)}`).join(", ")} }`;
    return `[[selector]]
selector = "${selector}"
check_overflows = true
entries = ${inline(entries)}${aliases.size ? `\nexports = ${inline(aliases)}` : ""}`;
  });
  await Bun.write(join(import.meta.dir, "runtime-inventory.toml"), inventory.join("\n\n") + "\n");
  console.log(`Prepared ${plans.length} calls on ${entries.length} checked source graphs`);
} else {
  throw new Error("Unexpected overflow generator arguments");
}
