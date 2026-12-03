import { deepStrictEqual, strictEqual } from "node:assert/strict";
import { join, resolve } from "node:path";
import { entry } from "../fixture";
import { pinnedSource } from "../load-terminal/guest";
import { nativeProjection, type Capture } from "./capture";
import { replay } from "./replay";

const ledger = resolve(import.meta.dir, "../../../../../starstream-ledger-krs");
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: {
  source: { $hex: string }; entry_path: string; fixture_arguments: number[];
} };
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.entry_path, entry);
const source = Buffer.from(inputs.source.$hex, "hex");
deepStrictEqual(source, await pinnedSource());
const input = await Bun.file(join(import.meta.dir, "native.json")).text();
const hash = Buffer.from(new Bun.CryptoHasher("sha256").update(input).digest());
deepStrictEqual(inputs.fixture_arguments, Array.from(hash), "Native capture bytes differ from the registered witness");
const capture = JSON.parse(input) as Capture;

async function observeNative() {
  const { Publish: { component, digest } } = await Bun.file(
    join(ledger, "kink/publication/score-http/cases/score-nonce-2.json"),
  ).json();
  const wasm = Buffer.from(component.$hex, "hex");
  strictEqual(digest.$hex, capture.created.digest);
  strictEqual(new Bun.CryptoHasher("sha256").update(wasm).digest("hex"), digest.$hex);
  const oracle = Bun.env.STARSTREAM_NATIVE_PUBLICATION_ORACLE ?? join(ledger, "kink/publication/generated/observe-publication");
  const run = Bun.spawnSync([oracle, "--score-http-outputs"], { stdin: wasm, stdout: "pipe", stderr: "pipe" });
  strictEqual(run.exitCode, 0, run.stderr.toString());
  const actual = JSON.parse(run.stdout.toString()) as Capture;
  deepStrictEqual(actual, capture);
  return nativeProjection(actual);
}

const observed = Bun.argv[2] === "--native" ? await observeNative() : await replay(capture, source);
const diagnostic = JSON.stringify(observed, (_key, value) => {
  if (value === null || typeof value !== "object" || Array.isArray(value)) return value;
  return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
