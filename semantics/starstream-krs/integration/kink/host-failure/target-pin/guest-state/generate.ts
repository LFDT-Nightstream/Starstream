import { strictEqual } from "node:assert";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../../typecheck/run";

const source = join(import.meta.dir, "../../reentry.star");
const discrepancy = await Bun.file(join(import.meta.dir, "../../target-pin-discrepancy.json")).json() as {
  fixture_sha256: string;
};
const sourceHash = new Bun.CryptoHasher("sha256").update(await Bun.file(source).bytes()).digest("hex");
strictEqual(sourceHash, discrepancy.fixture_sha256, "Host failure fixture must match the target-pin receipt");

const graph = elaborateGraph(loadModuleGraph(source));
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "checked.json"), JSON.stringify(graph));
