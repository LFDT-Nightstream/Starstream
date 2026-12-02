import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { parseExactJson } from "../../../../krs-run";
import { projectGuest, projectNative, type NativeCapture } from "./projection";
import { captureNative, pinnedSource } from "./prepare";
import { dispatch, type Control } from "./probe-validated-link";

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: {
  source: { $hex: string }; entry_path: string; fixture_arguments: number[];
}};
strictEqual(protocol,"kink-implementation/6");
strictEqual(inputs.entry_path,"score.star");
strictEqual(inputs.fixture_arguments.length,1);
const [variant] = inputs.fixture_arguments;
const source = Buffer.from(inputs.source.$hex,"hex");
deepStrictEqual(source,await pinnedSource());
const control = new Map<number,Control>([
  [1,"missing-provider"],[2,"wrong-provider-digest"],[3,"missing-checked-provider"],
]).get(variant);
ok(variant === 0 || control);

const mode = Bun.argv[2];
let observed: unknown;
if (mode === "--native" || mode === "--native-trace") {
  strictEqual(variant,0);
  const work = await mkdtemp(join(tmpdir(),"starstream-external-score-native-"));
  try {
    const capture = parseExactJson(captureNative(source,work).toString()) as NativeCapture;
    observed = mode === "--native-trace"
      ? { consumer: capture.consumer_digest, traces: capture.trace, output_storage: capture.output_storage }
      : projectNative(capture);
  } finally {
    await rm(work,{recursive:true,force:true});
  }
} else {
  strictEqual(mode,"--krs");
  const result = await dispatch(source,control);
  if (control) {
    ok("stage" in result);
    observed = result;
  } else {
    ok("checkpoint" in result);
    observed = projectGuest(result,result.consumer_digest);
  }
}
const diagnostic = JSON.stringify(observed,(_key,value) =>
  value !== null && typeof value === "object" && !Array.isArray(value) && !JSON.isRawJSON(value)
    ? Object.fromEntries(Object.keys(value).sort().map(key => [key,value[key]]))
    : value,
);
console.log(JSON.stringify({end:"final",cells:{diagnostic},readings:[]}));
