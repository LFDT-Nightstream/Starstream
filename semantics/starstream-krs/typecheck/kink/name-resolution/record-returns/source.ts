import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

export async function sourceBundle() {
  const main = await Bun.file(new URL("../qualified-annotations/fixtures/known-qualified-result.star", import.meta.url)).text();
  const record = await Bun.file(join(packageDirectory, "../../starstream-to-wasm/tests/inputs/struct_definition.star")).text();
  return { entry: "main.star", files: [["main.star", main], ["shapes.star", record]] as const };
}

export async function tupleBundle() {
  const entry = "tuple.star";
  const source = await Bun.file(join(packageDirectory, "interpret/kink/fixtures/execution/tuple-script-boundary.star")).text();
  return { entry, files: [[entry, source]] as const };
}
