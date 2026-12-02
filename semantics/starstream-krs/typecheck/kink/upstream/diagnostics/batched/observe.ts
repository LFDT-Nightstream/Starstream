import { join } from "node:path";
import { packageDirectory } from "../../../../../krs-run";
import { fixtures } from "./fixtures";

type Request = { protocol: string; inputs: { pgm?: { $text?: string } } };
type NativeResult = { end: string; refused?: { reason: string } };

try {
  const { protocol, inputs } = JSON.parse(await Bun.stdin.text()) as Request;
  const source = inputs?.pgm?.$text;
  if (protocol !== "kink-implementation/6" || typeof source !== "string") {
    throw new Error("Expected one Starstream source input");
  }
  const matches = (await fixtures()).filter((fixture) => fixture.source === source);
  if (matches.length !== 1) throw new Error("Expected a unique registered source fixture");
  const [fixture] = matches;
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const response = Bun.spawnSync([oracle, "--graph-check"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
      source: { $hex: Buffer.from(source).toString("hex") }, entry_path: `${fixture.test}.star`,
    } })), stdout: "pipe", stderr: "pipe",
  });
  if (response.exitCode !== 0) throw new Error(response.stderr.toString().trim());
  const answer = JSON.parse(response.stdout.toString()) as NativeResult;
  if (fixture.rejection === undefined) {
    if (answer.end !== "final") {
      throw new Error(`${fixture.id} expected native acceptance, got ${answer.refused?.reason ?? answer.end}`);
    }
    console.log(JSON.stringify(answer));
  } else {
    const expected = `type:entry:${fixture.rejection.code}`;
    if (answer.end !== "rejected" || answer.refused?.reason !== expected) {
      throw new Error(`${fixture.id} expected native ${expected}, got ${answer.refused?.reason ?? answer.end}`);
    }
    console.log(JSON.stringify({ end: "rejected", refused: {
      end: "crate::configuration::rejected", reason: fixture.rejection.reason,
    }, readings: [] }));
  }
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
