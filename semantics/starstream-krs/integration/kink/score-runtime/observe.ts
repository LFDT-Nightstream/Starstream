import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { entry, exportName, pinnedRevision, repository, sourceFile } from "./fixture";

type Methods = "End" | { Method: { name: string; rest: Methods } };
type ScoreProgress = {
  Live: {
    resource: { Declared: { kind: string; module: string; name: string } };
    point: number;
    storage: { chips: number; mult: number };
    methods: Methods;
  };
};
type Field = { name: string; type: "s32" | "s64"; value: string };
type NativeReadings = {
  fields: Field[];
  methods: string[][];
  output_count: number;
  dropped: boolean;
  events: unknown[];
};

const { protocol, inputs } = JSON.parse(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.entry_path, entry);
const source = Buffer.from(inputs.source.$hex, "hex");
const original = Bun.spawnSync(["git", "show", `${await pinnedRevision()}:${sourceFile}`], { cwd: repository });
if (original.exitCode !== 0) throw new Error(original.stderr.toString());
deepStrictEqual(source, Buffer.from(original.stdout), "Expected the exact pinned score example source");

function scoreOutput(
  count: number, live: boolean, suspension: number, chips: string, mult: string,
  methods: string[][], events: number,
) {
  return { outcome: "returned", output: { count, live, suspension, storage: { chips, mult }, methods }, events };
}

function nativeScore() {
  const response = Bun.spawnSync([join(import.meta.dir, ".native-oracle")], { stdin: source });
  if (response.exitCode !== 0) throw new Error(response.stderr.toString());
  const { fields, methods, dropped, events, output_count } = JSON.parse(response.stdout.toString()) as NativeReadings;

  // Keep the original native ABI storage assertion explicit.
  deepStrictEqual(fields.map(({ name, type }) => [name, type]), [
    ["yield", "s32"], ["chips", "s64"], ["mult", "s64"], ["yield1", "s32"], ["yield1-v1", "s32"],
  ]);
  strictEqual(fields[3].value, "1");
  strictEqual(fields[4].value, "2");
  return scoreOutput(output_count, !dropped, Number(fields[0].value),
    BigInt.asUintN(64, BigInt(fields[1].value)).toString(), BigInt.asUintN(64, BigInt(fields[2].value)).toString(),
    methods, events.length);
}

function methodsByDigest(methods: Methods) {
  const hashes = [];
  while (methods !== "End") {
    const digest = Buffer.from(new Bun.CryptoHasher("sha256").update(methods.Method.name).digest());
    hashes.push([0, 8, 16, 24].map(offset => digest.readBigUInt64LE(offset).toString()));
    methods = methods.Method.rest;
  }
  return hashes;
}

async function krsScore() {
  const graph = await loadFixtureGraph({
    ...inputs,
    workspace: false,
    fixture_paths: [],
    fixture_sources: [],
  });
  const artifact = elaborateGraph(graph);
  const run = invokeExport(artifact, { contract: entry, name: exportName, arguments: [] });
  strictEqual(run.class, "finished");
  const report = run.cells.guest_outcome as { Returned?: { ty: string; value: string; resources: Record<string, ScoreProgress> } };
  ok(report?.Returned, "Expected a returning coordination script");
  strictEqual(report.Returned.ty, "Unit");
  strictEqual(report.Returned.value, "Unit");
  const outputs = Object.values(report.Returned.resources);
  strictEqual(outputs.length, 1);
  const [output] = outputs;
  ok(output.Live, "Expected a live ScoreProgress output");
  const { resource, point, storage, methods } = output.Live;
  deepStrictEqual(resource, { Declared: { module: entry, kind: "Utxo", name: "ScoreProgress" } });
  deepStrictEqual(Object.keys(storage).sort(), ["chips", "mult"]);
  const guest = run.cells.guest as { trace: { application_events: unknown[] } };
  return scoreOutput(outputs.length, true, point, String(storage.chips), String(storage.mult),
    methodsByDigest(methods), guest.trace.application_events.length);
}

const observation = Bun.argv[2] === "--native" ? nativeScore() : await krsScore();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
