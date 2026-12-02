import { deepStrictEqual } from "node:assert";
import { join } from "node:path";
import { packageDirectory } from "../../../starstream-krs/krs-run";
import { artifact, cases, source } from "./fixture";

const protocol = "kink-implementation/6";
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
type Fixture = (typeof cases)[keyof typeof cases];

async function nativeObservation(invocations: Fixture["invocations"], replies: Fixture["replies"]) {
  const sourceHex = Buffer.from(await Bun.file(source).arrayBuffer()).toString("hex");
  const native = Bun.spawnSync([oracle], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
      source: { $hex: sourceHex },
      actions: invocations.map(({ CallExport }) => ({ CallScript: CallExport })),
      host_replies: replies.filter((reply) => "Result" in reply),
    } })), stdout: "pipe", stderr: "pipe",
  });
  if (native.exitCode !== 0) throw new Error(native.stderr.toString().trim());
  return JSON.parse(native.stdout.toString()) as { end: string; reason?: string };
}

if (Bun.argv[2] === "--check-wrong-type") {
  const { invocations, replies } = cases["slot-reply-wrong-type"];
  const native = await nativeObservation(invocations, replies);
  deepStrictEqual(native, { end: "could-not-apply", readings: [], reason: "expected an i64 Cardano response" });
  console.log(JSON.stringify(native));
} else {
  const request = await Bun.stdin.json() as {
    protocol: string;
    inputs: { program: unknown; invocations: unknown; replies: unknown };
  };
  if (request.protocol !== protocol) throw new Error("Unsupported KINK implementation protocol");
  const { inputs } = request;
  deepStrictEqual(inputs.program, await Bun.file(artifact).json());
  const { invocations, replies } = Bun.deepEquals(inputs.invocations, cases["later-height-rejected"].invocations)
    ? cases["later-height-rejected"]
    : cases["current-slot-rejected"];
  deepStrictEqual(inputs.invocations, invocations);
  deepStrictEqual(inputs.replies, replies);

  // The native fixture rejects the next request when the response queue runs out.
  const [, failure] = replies;
  if (failure?.Failed === undefined) throw new Error("Invalid fixture");
  const errorMessage = failure.Failed.reason;
  const { end, reason } = await nativeObservation(invocations, replies);
  if (end !== "could-not-apply" || !reason?.startsWith("failed to call function:") || !reason.endsWith(`: ${errorMessage}`)) {
    throw new Error(`Expected the native Cardano host error ${errorMessage}, observed ${end}: ${reason}`);
  }
  console.log(JSON.stringify({
    end: "final", cells: { outcome: "trap", reason: "", guest_outcome: { Trapped: { kind: "host-failure" } } }, readings: [],
  }));
}
