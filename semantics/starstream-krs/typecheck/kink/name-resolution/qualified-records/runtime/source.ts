import { join } from "node:path";
import { packageDirectory } from "../../../../../krs-run";

export async function sourceBundle() {
  const main = await Bun.file(new URL("../fixtures/main.star", import.meta.url)).text();
  const record = await Bun.file(join(packageDirectory, "../../starstream-to-wasm/tests/inputs/struct_definition.star")).text();
  return { entry: "main.star", files: [["main.star", main], ["shapes.star", record]] as const };
}
