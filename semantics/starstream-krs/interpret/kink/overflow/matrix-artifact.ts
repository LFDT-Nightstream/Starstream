import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../../typecheck/run";
import { matrixEntry, matrixFile, pinnedMatrixSource, type Width } from "./matrix-source";

function matchesMatrix(graph: unknown, width: Width) {
  const kind = width.toUpperCase();
  const id = matrixEntry(width);
  const parameter = (name: string, slot: number) => ({ Parameter: { name, slot, ty: kind } });
  const argument = (slot: number) => ({ Argument: { slot, ty: kind } });
  const operators = [
    ["add", "Add"], ["sub", "Subtract"], ["mul", "Multiply"], ["div", "Divide"], ["rem", "Remainder"],
  ];
  const definitions: unknown[] = operators.map(([name, op]) => ({ Script: {
    name, parameters: [parameter("x", 0), parameter("y", 1)], result: kind,
    body: { Tail: { value: { Binary: { left: argument(0), op, right: argument(1), ty: kind } } } },
  } }));
  if (width.startsWith("i")) definitions.push({ Script: {
    name: "neg", parameters: [parameter("x", 0)], result: kind,
    body: { Tail: { value: { Negate: { operand: argument(0), ty: kind } } } },
  } });
  return isDeepStrictEqual(graph, { Modules: { entries: [id], modules: [
    { Module: { id, imports: {}, program: { Definitions: { definitions } } } },
  ] } });
}

export async function checkedMatrix(width: Width) {
  pinnedMatrixSource(width);
  const cache = Bun.file(width === "u64"
    ? join(import.meta.dir, "u64-checked/generated/checked.json")
    : join(import.meta.dir, "checked-widths/generated", `${width}.checked.json`));
  if (await cache.exists()) {
    const graph: unknown = await cache.json();
    if (matchesMatrix(graph, width)) {
      console.log(`Reused checked ${width} matrix`);
      return graph;
    }
  }
  const checked = checkGraph(loadModuleGraph(matrixFile(width)));
  if (checked.class !== "finished" || checked.cells.outcome !== "completed") {
    throw new Error(`Pinned ${width} matrix did not check (${checked.reason ?? checked.cells.reason ?? checked.class})`);
  }
  console.log(`Checked ${width} matrix from source`);
  return checked.cells.typed_module_graph;
}
