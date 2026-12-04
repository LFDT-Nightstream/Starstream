import { join } from "node:path";
import { parseExactJson } from "../../../../krs-run";
import { exactInteger } from "../matrix-source";
import { pinnedCalls, revision } from "./fixture";

const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: {
    entry: string;
    check_overflows: boolean;
    invocations: { CallExport: { name: string; arguments: unknown[] } }[];
  };
};
const { inputs } = request;
const target = inputs.invocations?.[0]?.CallExport;
if (request.protocol !== "kink-implementation/6" || inputs.invocations.length !== 1 ||
    !target || typeof inputs.check_overflows !== "boolean") {
  throw new Error(`Expected one pinned bitwise call with an overflow mode, received ${Object.keys(inputs)}`);
}

const args = target.arguments.map(exactInteger);
const row = (await pinnedCalls()).find((row) => row.entry === inputs.entry && row.name === target.name &&
  row.checked === inputs.check_overflows && row.argumentsForKrs.length === args.length &&
  row.argumentsForKrs.every((value, index) => value === args[index]));
if (!row) throw new Error("Call is absent from the pinned bitwise Core tests");

const oracle = Bun.env.STARSTREAM_NATIVE_BITWISE_ORACLE ?? join(import.meta.dir, ".native-oracle");
const provenance = await Bun.file(oracle + ".provenance.json").json() as { nativePin: string; observerSha256: string };
const binary = await Bun.file(oracle).arrayBuffer();
if (provenance.nativePin !== revision || provenance.observerSha256 !== Bun.CryptoHasher.hash("sha256", binary, "hex")) {
  throw new Error("Bitwise oracle does not match the pinned observer");
}
const response = Bun.spawnSync([oracle], {
  stdin: Buffer.from(JSON.stringify({
    source: row.source, export: row.export, checked: row.checked, carrier: row.carrier,
    arguments: row.nativeArguments.map(String), resultType: row.resultType,
  })),
  stdout: "pipe", stderr: "pipe",
});
if (response.exitCode !== 0) throw new Error(response.stderr.toString());
await Bun.write(Bun.stdout, response.stdout);
