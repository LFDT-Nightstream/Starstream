import { join } from "node:path";
import { packageDirectory } from "../../../../../../krs-run";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { graph?: { Modules: { entries: (string | { $string: string })[] } } };
};
const [term, ...rest] = inputs.graph?.Modules.entries ?? [];
const entry = typeof term === "string" ? term : term?.$string;
if (protocol !== "kink-implementation/6" || rest.length || !entry
  || !["named.star", "namespace.star", "collision.star", "hidden.star"].includes(entry)) {
  throw Error("Expected the ABI import fixture workspace");
}
const bytes = async (file: string) => ({
  $hex: Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", file)).bytes()).toString("hex"),
});
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const run = Bun.spawnSync([oracle, "--graph-check"], {
  stdin: Buffer.from(JSON.stringify({
    protocol,
    inputs: {
      entry_path: entry,
      source: await bytes(entry),
      fixture_paths: ["provider.star"],
      fixture_sources: [await bytes("provider.star")],
    },
  })),
});
if (run.exitCode !== 0) throw Error(run.stderr.toString());
if (entry === "hidden.star") {
  const result = JSON.parse(run.stdout.toString()) as { end: string; refused?: { reason: string } };
  if (result.end !== "rejected" || result.refused?.reason !== "type:entry:E0011") {
    throw Error(`Expected an unknown ABI annotation, got ${run.stdout.toString()}`);
  }
  console.log(JSON.stringify({
    end: "rejected", refused: { end: "crate::module_graph::reject", reason: "unknown-parameter-type" }, readings: [],
  }));
} else {
  await Bun.write(Bun.stdout, run.stdout);
}
