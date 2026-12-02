import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { dependency, entry, fixture } from "./source";

const request = await Bun.stdin.json();
if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");

const bytes = async (path: string) => ({ $hex: Buffer.from(await Bun.file(join(fixture, path)).bytes()).toString("hex") });
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--diagnostics"], {
  stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs: {
    workspace: true, entry_path: entry, source: await bytes(entry),
    fixture_paths: [dependency], fixture_sources: [await bytes(dependency)],
  } })),
  stdout: "pipe",
  stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
const { refused, ...answer } = JSON.parse(result.stdout.toString());
// The compiler end label belongs to its own definition. Keep the phase and
// rendered diagnostic in the checked-graph corpus's native snapshot.
if (refused) answer.message = `${refused.reason}\n${answer.message}`;
console.log(JSON.stringify(answer));
