import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { pgm: { $text: string } };
};
const source = request.inputs.pgm.$text;
if (request.protocol !== "kink-implementation/6" || typeof source !== "string") {
  throw Error("Expected a Starstream source input");
}
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--graph-check"], {
  stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs: {
    source: { $hex: Buffer.from(source).toString("hex") }, entry_path: "wit-package.star",
  } })),
});
if (result.exitCode !== 0) throw Error(result.stderr.toString());
const answer = JSON.parse(result.stdout.toString());
if (answer.end === "final") {
  console.log(JSON.stringify(answer));
} else {
  const reason = new Map([
    ["type:entry:E0035", "unknown-import-package"],
    ["type:entry:E0030", "call-argument-count"],
    ["type:entry:E0039", "runtime-required"],
    ["type:entry:E0017", "unknown-namespace"],
  ]).get(answer.refused?.reason);
  if (answer.end !== "rejected" || reason === undefined) {
    throw Error("Unexpected native diagnostic: " + JSON.stringify(answer));
  }
  console.log(JSON.stringify({
    end: "rejected", refused: { end: "crate::configuration::rejected", reason }, readings: [],
  }));
}
