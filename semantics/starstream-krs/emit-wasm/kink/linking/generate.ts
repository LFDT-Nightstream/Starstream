import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadWorkspaceGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { entry, workspace } from "./fixtures";

const generated = join(import.meta.dir, "generated");
const program = elaborateGraph(loadWorkspaceGraph(workspace));
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "cross-contract.typed.json"), JSON.stringify(program));

const cases = {
  "attested-callee": "Run the upstream exported script and anonymous test through the linked artifact.",
  "missing-callee": "Remove the callee from the link registry after packaging and observe instantiation failure.",
};
for (const [id, reason] of Object.entries(cases)) {
  await Bun.write(join(generated, `${id}.toml`), `[provenance]
found_by = "starstream-to-wasm/tests/multifile/cross_contract"
reason = ${JSON.stringify(reason)}

[inputs]
PGM = { "$data-file" = "cross-contract.typed.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ CallExport = { name = "run", arguments = [] } }]
`);
}
