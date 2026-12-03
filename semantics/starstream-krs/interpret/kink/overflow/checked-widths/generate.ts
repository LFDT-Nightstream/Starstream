import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { checkGraph } from "../../../../typecheck/run";
import { integerInput, matrixEntry, matrixFile, nativeTest, pinnedMatrixSource, revision, selector } from "../matrix-source";
import { variants, widths, type CheckedWidth } from "./fixture";

const generated = join(import.meta.dir, "generated");
const directory = join(generated, "cases");

async function prepare(width: CheckedWidth) {
  pinnedMatrixSource(width);
  const cases = join(directory, width);
  await mkdir(cases, { recursive: true });
  const checked = checkGraph(loadModuleGraph(matrixFile(width)));
  if (checked.class !== "finished" || checked.cells.outcome !== "completed") {
    throw new Error(`Pinned ${width} matrix did not check (${checked.reason ?? checked.cells.reason ?? checked.class})`);
  }
  await Bun.write(join(generated, `${width}.checked.json`), JSON.stringify(checked.cells.typed_module_graph));
  for (const { id, name, arguments: args, result } of variants(width)) {
    const trapped = result === "trap";
    const expected = trapped ? '{ Trapped = { kind = "integer-trap" } }'
      : `{ Returned = { ty = "${width.toUpperCase()}", value = ${integerInput(result)}, resources = {} } }`;
    await Bun.write(join(cases, `${id}.toml`), `[provenance]
found_by = "${nativeTest}::${selector}"
reason = "Pinned ${revision.slice(0, 12)} ${width} assertion ${name}(${args.join(", ")})"

[inputs]
PGM = { "$data-file" = "../../${width}.checked.json" }
ENTRY = "${matrixEntry(width)}"
ACTIONS = [{ CallExport = { name = "${name}", arguments = [${args.map(integerInput).join(", ")}] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "guest_outcome"]

[expect.cells]
outcome = "${trapped ? "trap" : "completed"}"
guest_outcome = ${expected}
`);
  }
  console.log(`Prepared ${width}`);
}

const requested = Bun.argv.slice(2);
const selected = requested.length ? requested.map((id) => {
  const width = widths.find((candidate) => candidate === id);
  if (!width) throw new Error(`Unsupported checked width ${id}`);
  return width;
}) : [...widths];
await mkdir(directory, { recursive: true });
if (selected.length === 1) {
  await prepare(selected[0]);
} else {
  // Every width uses the same parser and checker definitions. Prepare two at a time.
  for (let index = 0; index < selected.length; index += 2) {
    await Promise.all(selected.slice(index, index + 2).map(async (width) => {
      const child = Bun.spawn([process.execPath, import.meta.path, width], { stdout: "inherit", stderr: "inherit" });
      if (await child.exited !== 0) throw new Error(`Failed to prepare ${width}`);
    }));
  }
}
