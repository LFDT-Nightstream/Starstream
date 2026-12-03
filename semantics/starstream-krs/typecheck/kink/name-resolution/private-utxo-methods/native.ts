import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

const request = await Bun.stdin.json() as {protocol: string; inputs: {pgm: {$text: string}}};
const native = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const source = request.inputs.pgm.$text;
if (!native || request.protocol !== "kink-implementation/6" || typeof source !== "string") {
  throw Error("Expected a native oracle and exact Starstream source");
}
const result = Bun.spawnSync([native, "--graph-check"], {
  stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs: {
    source: {$hex: Buffer.from(source).toString("hex")}, entry_path: "private-method.star",
  }})),
});
if (result.exitCode !== 0) throw Error(result.stderr.toString());
const answer = JSON.parse(result.stdout.toString());
if (answer.end === "final") {
  console.log(JSON.stringify(answer));
} else {
  const reason = new Map([
    ["type:entry:E0001", "unbound-name"],
    ["type:entry:E0048", "abi-method-not-found"],
  ]).get(answer.refused?.reason);
  if (answer.end !== "rejected" || !reason) throw Error(JSON.stringify(answer));
  console.log(JSON.stringify({
    end: "rejected", refused: {end: "crate::configuration::rejected", reason}, readings: [],
  }));
}
