import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { parseSource } from "../../../syntax/run";
import { elaborateGraph } from "../../../typecheck/run";
import { cases, consumer, entry, providerDirectory } from "./fixture";

const generated = join(import.meta.dir, "generated");
const consumerSource = parseSource(consumer);
await mkdir(generated, { recursive: true });

for (const { scenario, provider } of cases) {
  const graph = elaborateGraph({ Modules: {
    entries: [entry],
    modules: [
      { Module: { id: entry, source: consumerSource, imports: { $map: [] } } },
      { Module: { id: provider, source: parseSource(join(providerDirectory, provider)), imports: { $map: [] } } },
    ],
  } });
  const resource = { Declared: { module: provider, kind: "Utxo", name: "Provider" } };
  const handle = { id: 0, resource };
  const actions = [{ CallExport: { name: "maybe_hello", arguments: [{ Handle: handle }] } }];
  const hydration = [{ Snapshot: { ...handle, point: 1, storage: { $map: [] }, arguments: [], locals: { $map: [] } } }];
  const typedFile = `${scenario}.typed.json`;
  const invocation = `${scenario}.invocation.json`;
  const snapshot = `${scenario}.hydration.json`;
  await Promise.all([
    Bun.write(join(generated, typedFile), JSON.stringify(graph)),
    Bun.write(join(generated, invocation), JSON.stringify(actions)),
    Bun.write(join(generated, snapshot), JSON.stringify(hydration)),
    Bun.write(join(generated, `${scenario}.toml`), `[provenance]
found_by = "Archived KINK execution case starstream-to-wasm/tests/inputs/if_abi.star#${scenario}"
reason = "Compare the original borrowed UTXO capability probe with native component execution"

[inputs]
PGM = { "$data-file" = "${typedFile}" }
ENTRY = "${entry}"
ACTIONS = { "$data-file" = "${invocation}" }
HYDRATED = { "$data-file" = "${snapshot}" }
`),
  ]);
}
