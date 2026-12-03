import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: { pgm: { $text: string } } };
const source = inputs.pgm.$text;
if (protocol !== "kink-implementation/6" || typeof source !== "string") throw Error("Expected exact Starstream source");
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--graph-check"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
    source: { $hex: Buffer.from(source).toString("hex") }, entry_path: "empty-match.star",
  } })),
});
if (result.exitCode !== 0) throw Error(result.stderr.toString());
const response = JSON.parse(result.stdout.toString());
if (response.end === "final") {
  console.log(JSON.stringify({ end: "final", readings: [] }));
} else {
  const reason = new Map([
    ["type:entry:E0001", "unbound-name"],
    ["type:entry:E0016", "unknown-record-constructor"],
    ["type:entry:E0017", "unknown-namespace"],
    ["type:entry:E0021", "field-access-requires-record"],
    ["type:entry:E0027", "non-exhaustive-match"],
  ]).get(response.refused?.reason);
  if (response.end !== "rejected" || !reason) throw Error(JSON.stringify(response));
  console.log(JSON.stringify({
    end: "rejected", refused: { end: "crate::configuration::rejected", reason }, readings: [],
  }));
}
