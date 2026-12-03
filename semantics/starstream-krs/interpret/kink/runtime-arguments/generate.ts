import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";

const directory = join(import.meta.dir, "generated");
await mkdir(directory, { recursive: true });
const entry = "invoke.star";
const artifact = elaborateGraph(loadModuleGraph(join(import.meta.dir, entry)), {
  "example:fixture/host#combine": { Runtime: {
    function: { Wit: { namespace: "example", package: "fixture", interface: "host", name: "combine" } },
    parameters: ["I64", "Bool", "I64", "I64"],
    result: "I64",
  } },
  "example:fixture/host#readValue": { Runtime: {
    function: { Wit: { namespace: "example", package: "fixture", interface: "host", name: "read-value" } },
    parameters: [],
    result: "I64",
  } },
});
await Bun.write(join(directory, "invoke.typed.json"), JSON.stringify(artifact));

const cases = [
  { name: "wait-for-arguments", replies: [42, 7] },
  { name: "resume-with-result", replies: [42, 7, 145] },
];
await Promise.all(cases.map(({ name, replies }) => Bun.write(join(directory, `${name}.toml`), `
[provenance]
found_by = "Interpreter host interface"
reason = "Run the original Starstream source with an embedding-supplied signature and replies."

[inputs]
PGM = { "$data-file" = "invoke.typed.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ CallExport = { name = "run", arguments = [] } }]
HOST_REPLIES = [${replies.map((value, id) => `{ Result = { id = ${id}, value = ${value} } }`).join(", ")}]
`)));
