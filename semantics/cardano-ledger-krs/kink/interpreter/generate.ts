import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { checkedProgram } from "../../../starstream-krs/typecheck/run";
import { auditBindings } from "../interface";

const source = join(import.meta.dir, "../context.star");
const generated = join(import.meta.dir, "generated");
const checked = checkedProgram(source, await auditBindings());
const sourceHex = Buffer.from(await Bun.file(source).arrayBuffer()).toString("hex");
const i64Minimum = -(1n << 63n);
const i64Maximum = (1n << 63n) - 1n;
const cases = [
  { id: "read-height", scripts: ["height_value"], replies: [9007199254740993n] },
  { id: "read-height-minimum", scripts: ["height_value"], replies: [i64Minimum] },
  { id: "read-height-then-slot", scripts: ["context"], replies: [17n, i64Maximum] },
  { id: "read-height-then-slot-minimum", scripts: ["context"], replies: [-9007199254740993n, i64Minimum] },
  { id: "read-across-invocations", scripts: ["height_value", "context", "height_value"], replies: [31n, -7n, 47n, 9007199254740995n] },
];

await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "context.typed.json"), JSON.stringify(checked));
for (const { id, scripts, replies } of cases) {
  const hostReplies = replies.map((value, id) => `{ Result = { id = ${id}, value = ${value} } }`);
  await Bun.write(join(generated, `${id}.toml`), `[provenance]
found_by = "starstream-to-wasm/wit/cardano.wit"
reason = "Check request order and the exact signed 64-bit result of ${scripts.join(", ")} in semantics/cardano-ledger-krs/kink/context.star."

[inputs]
PGM = { "$data-file" = "context.typed.json" }
SOURCE = { "$hex" = ${JSON.stringify(sourceHex)} }
ACTIONS = [${scripts.map((script) => `{ CallScript = { name = ${JSON.stringify(script)}, arguments = [] } }`).join(", ")}]
HOST_REPLIES = [${hostReplies.join(", ")}]
`);
}
