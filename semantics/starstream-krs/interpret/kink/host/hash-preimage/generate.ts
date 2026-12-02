import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { artifact, instantiateHash, wasmPath } from "../compiled-wasm/fixture";
import { bytes, cases, entry, nativeSource } from "./fixture";

type Reply = { Result: { id: number; value: { $int: string } } };

const directory = join(import.meta.dir, "generated");
async function writeCase(id: string, index: number, reason: string, replies: Reply[]) {
  await Bun.write(join(directory, `${id}.replies.json`), JSON.stringify(replies));
  await Bun.write(join(directory, `${id}.toml`), `[provenance]
found_by = ${JSON.stringify(`${entry}/test-${index + 1}`)}
reason = ${JSON.stringify(reason)}

[inputs]
PGM = { "$data-file" = "checked-graph.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(entry)}, index = ${index} } }]
HOST_REPLIES = { "$data-file" = ${JSON.stringify(`${id}.replies.json`)} }
`);
}

export async function generateCases() {
  const hash = await instantiateHash();
  for (const [index, { id, description, operands }] of cases.entries()) {
    const replies: Reply[] = [];
    for (const [requestId, operand] of operands.entries()) {
      await writeCase(`${id}-request-${requestId}`, index, `Inspect request ${requestId} from ${description}.`, replies);
      replies.push({ Result: { id: requestId, value: { $int: String(hash(BigInt(operand))) } } });
    }
    await writeCase(id, index, `Run the original hash-preimage embedded test ${description} with the imported binary.`, replies);
  }
}

if (import.meta.main) {
  await mkdir(directory, { recursive: true });
  const graph = await loadFixtureGraph({
    entry_path: entry, source: await bytes(nativeSource), workspace: false,
    fixture_paths: [artifact], fixture_sources: [await bytes(wasmPath)],
  });
  await Bun.write(join(directory, "checked-graph.json"), JSON.stringify(elaborateGraph(graph)));
  await generateCases();
}
