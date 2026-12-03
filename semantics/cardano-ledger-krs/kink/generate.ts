import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { checkedProgram } from "../../starstream-krs/typecheck/run";
import { auditBindings } from "./interface";

const source = join(import.meta.dir, "context.star");
const generated = join(import.meta.dir, "generated");
const checked = checkedProgram(source, await auditBindings());
const sourceHex = Buffer.from(await Bun.file(source).arrayBuffer()).toString("hex");
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "context.typed.json"), JSON.stringify(checked));

const cases = [
  { id: "read-height", script: "height_value", replies: [9007199254740993n] },
  { id: "read-height-then-slot", script: "context", replies: [17n, 9223372036854775807n] },
];
for (const { id, script, replies } of cases) {
  const hostReplies = replies.map((value, id) => `{ Result = { id = ${id}, value = ${value} } }`);
  await Bun.write(join(generated, `${id}.toml`), `[provenance]
found_by = "starstream-to-wasm/wit/cardano.wit"
reason = "Observe Cardano function selection, reply width, and execution order through each engine."

[inputs]
PGM = { "$data-file" = "context.typed.json" }
SOURCE = { "$hex" = ${JSON.stringify(sourceHex)} }
ACTIONS = [{ CallScript = { name = ${JSON.stringify(script)}, arguments = [] } }]
HOST_REPLIES = [${hostReplies.join(", ")}]
`);
}
