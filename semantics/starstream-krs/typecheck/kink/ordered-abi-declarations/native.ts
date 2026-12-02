import assert from "node:assert/strict";
import { basename, join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { fixtureSources, negatives } from "./fixtures";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { graph: { Modules: { entries: (string | { $string: string })[] } } };
};
assert.equal(protocol, "kink-implementation/6");
const [entryTerm, extra] = inputs.graph.Modules.entries;
assert.equal(extra, undefined);
const entry = typeof entryTerm === "string" ? entryTerm : entryTerm.$string;
const [source, ...dependencies] = fixtureSources(entry);
const bytes = async (path: string) => ({ $hex: (await Bun.file(join(import.meta.dir, "fixtures", path)).bytes()).toHex() });
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--graph-check"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
    entry_path: entry, source: await bytes(source),
    fixture_paths: dependencies.map(path => basename(path)), fixture_sources: await Promise.all(dependencies.map(bytes)),
  } })),
});
assert.equal(result.exitCode, 0, result.stderr.toString());
const observed = JSON.parse(result.stdout.toString());
if (Object.hasOwn(negatives, entry)) {
  const diagnostic = negatives[entry as keyof typeof negatives];
  assert.equal(observed.end, "rejected");
  assert.equal(observed.refused.reason, `type:entry:${diagnostic.native}`);
  console.log(JSON.stringify({ ...observed, refused: { end: "crate::module_graph::reject", reason: diagnostic.reason } }));
} else {
  assert.equal(observed.end, "final");
  console.log(JSON.stringify(observed));
}
