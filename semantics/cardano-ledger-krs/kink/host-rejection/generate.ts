import { mkdir } from "node:fs/promises";
import { dirname, join } from "node:path";
import { checkedProgram } from "../../../starstream-krs/typecheck/run";
import { auditBindings } from "../interface";
import { artifact, cases, source } from "./fixture";

const directory = dirname(artifact);
await mkdir(directory, { recursive: true });
await Bun.write(artifact, JSON.stringify(checkedProgram(source, await auditBindings())));
for (const [name, { invocations, replies, reason }] of Object.entries(cases)) {
  const actions = invocations.map(({ CallExport: { name } }) =>
    `{ CallExport = { name = ${JSON.stringify(name)}, arguments = [] } }`);
  const hostReplies = replies.map((reply) => "Failed" in reply && reply.Failed !== undefined
    ? `{ Failed = { id = ${reply.Failed.id}, reason = ${JSON.stringify(reply.Failed.reason)} } }`
    : `{ Result = { id = ${reply.Result.id}, value = ${reply.Result.value} } }`);
  await Bun.write(join(directory, `${name}.toml`), `[provenance]
found_by = "Cardano context.star and the typed host reply boundary"
reason = ${JSON.stringify(reason)}

[inputs]
PGM = { "$data-file" = "context.typed.json" }
ACTIONS = [${actions.join(", ")}]
HOST_REPLIES = [
  ${hostReplies.join(",\n  ")},
]
`);
}
