import { join } from "node:path";
import { withEmittedComponent } from "../../starstream-krs/emit-wasm/kink/wasmtime";
import { packageDirectory, parseExactJson } from "../../starstream-krs/krs-run";
import { verifyComponentInterface } from "./interface";

const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { pgm: unknown; actions: unknown; host_replies: unknown; check_overflows?: boolean };
};
if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
const { pgm, actions, host_replies, check_overflows = true } = request.inputs;
const observation = await withEmittedComponent(pgm, check_overflows, undefined, async (path) => {
  verifyComponentInterface(path);
  const component = Buffer.from(await Bun.file(path).arrayBuffer()).toString("hex");
  const result = Bun.spawnSync([join(packageDirectory, "target/debug/starstream-native-oracle"), "--component-run"], {
    stdin: Buffer.from(JSON.stringify({
      protocol: request.protocol,
      inputs: { component: { $hex: component }, actions, host_replies },
    })),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return result.stdout.toString();
});
console.log(observation);
