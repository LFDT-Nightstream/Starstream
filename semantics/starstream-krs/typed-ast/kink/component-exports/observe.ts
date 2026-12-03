import { deepStrictEqual, strictEqual } from "node:assert";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { checkedFile, checkedProgram, fixture, moduleId } from "./prepare";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; module_id: string; checked: unknown };
};
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.module_id, moduleId);
const source = Buffer.from(inputs.source.$hex, "hex");
deepStrictEqual(source, Buffer.from(await Bun.file(fixture).arrayBuffer()));
const prepared = parseExactJson(await Bun.file(checkedFile).text());
deepStrictEqual(inputs.checked, prepared, "The KINK case must use the generated checked program");

function nativeSpellings() {
  const pinned = Bun.env.STARSTREAM_NATIVE_EXPORT_COLLISION_ORACLE ?? (Bun.env.STARSTREAM_NATIVE_ORACLE ? undefined :
    join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-export-collision-probe"));
  if (pinned && Bun.file(pinned).size > 0) {
    const result = Bun.spawnSync([pinned, fixture]);
    if (!result.success) throw new Error(result.stderr.toString());
    const answer = JSON.parse(result.stdout.toString()) as { source: string; core_exports: { index: number; name: string }[] };
    strictEqual(answer.source, "accepted");
    strictEqual(new Set(answer.core_exports.map(({ index }) => index)).size, answer.core_exports.length);
    return answer.core_exports.map(({ name }) => name).sort();
  }
  if (Bun.env.STARSTREAM_NATIVE_EXPORT_COLLISION_ORACLE) throw new Error(`No pinned observer at ${pinned}`);
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--core-wasm"], { stdin: Buffer.from(JSON.stringify({
    protocol, inputs: { source: inputs.source, entry_path: moduleId },
  })) });
  if (!result.success) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString()) as { end: string; cells: { wat: Record<string, string> } };
  strictEqual(answer.end, "final");
  const wat = answer.cells.wat[moduleId];
  strictEqual(typeof wat, "string");
  // Only the root core module's function exports, before custom-section WAT.
  const core = wat.split('  (@custom "component-type"')[0];
  const exports = [...core.matchAll(/^  \(export "([^"]+)" \(func (\d+)\)\)$/gm)];
  strictEqual(new Set(exports.map((entry) => entry[2])).size, exports.length);
  return exports.map((entry) => entry[1]).sort();
}

async function krsSpellings() {
  const actual = await checkedProgram(inputs.source);
  deepStrictEqual(actual, prepared, "The checked artifact differs from the prepared input");
  const scratch = await mkdtemp(join(tmpdir(), "starstream-export-spellings-"));
  try {
    const caseFile = join(scratch, "case.json");
    await Bun.write(caseFile, JSON.stringify({ inputs: {
      PGM: "Observe", MODULE_ID: moduleId, CHECKED: actual, SOURCE: inputs.source,
    } }));
    const run = Bun.spawnSync([
      Bun.env.KRS ?? "krs", "run",
      "--package", "starstream-typed-ast", "--definition", "component-exports",
      "--case", caseFile, "--output", "end",
    ], { cwd: resolve(import.meta.dir, "../../..") });
    if (!run.success) throw new Error(run.stderr.toString());
    const result = parseExactJson(run.stdout.toString()) as { class: string; cells: { spellings: string[] } };
    strictEqual(result.class, "finished");
    return result.cells.spellings.sort();
  } finally {
    await rm(scratch, { recursive: true, force: true });
  }
}

const spellings = Bun.argv[2] === "--native" ? nativeSpellings() : await krsSpellings();
console.log(JSON.stringify({ end: "final", cells: { outcome: "completed", spellings }, readings: [] }));
