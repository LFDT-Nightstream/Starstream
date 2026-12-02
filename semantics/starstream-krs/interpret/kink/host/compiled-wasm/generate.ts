import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { checkedCaller, instantiateHash } from "./fixture";

const directory = join(import.meta.dir, "generated");
await mkdir(directory, { recursive: true });
await Bun.write(join(directory, "checked-caller.json"), JSON.stringify(checkedCaller));
const hash = await instantiateHash();
const integerReply = (input: bigint) => `{ "$int" = "${hash(input)}" }`;

const cases = [
  { name: "hash-one", input: 1n, reply: integerReply(1n) },
  { name: "hash-two", input: 2n, reply: integerReply(2n) },
  { name: "await-reply", input: 2n },
  { name: "bad-reply-type", input: 2n, reply: "true" },
  { name: "bad-reply-id", input: 2n, reply: integerReply(2n), id: 1 },
];
for (const { name, input, reply, id = 0 } of cases) {
  const replies = reply === undefined ? "[]" : `[{ Result = { id = ${id}, value = ${reply} } }]`;
  await Bun.write(join(directory, `${name}.toml`), `[inputs]
PGM = { "$data-file" = "checked-caller.json" }
ACTIONS = [{ CallExport = { name = "hash", arguments = [${input}] } }]
HOST_REPLIES = ${replies}
`);
}
