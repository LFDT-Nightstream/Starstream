import { deepStrictEqual, strictEqual } from "node:assert";
import { checkedFile, checkedProgram, fixture } from "../prepare";

const [mode, ...extra] = Bun.argv.slice(2);
if (extra.length || (mode !== undefined && mode !== "--check")) throw new Error("Usage: bun prepare.ts [--check]");

function contents(path: string | URL) {
  return Bun.file(path).arrayBuffer().then((source) => ({ $hex: Buffer.from(source).toString("hex") }));
}

const original = await checkedProgram(await contents(fixture));
deepStrictEqual(original, await Bun.file(checkedFile).json(), "The existing collision checked artifact must match current source checking");

for (const id of ["unique-coordinator-exports", "collision-groups"]) {
  const source = await contents(new URL(`fixtures/${id}.star`, import.meta.url));
  const program = JSON.stringify(await checkedProgram(source, id + ".star"), null, 2) + "\n";
  const checked = new URL(`generated/${id}.json`, import.meta.url);
  if (mode === "--check") strictEqual(await Bun.file(checked).text(), program, "Stale checked fixture " + id);
  else await Bun.write(checked, program);
}
