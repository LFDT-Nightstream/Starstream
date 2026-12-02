import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join, resolve } from "node:path";
import { invokeExport } from "../../../../interpret/run";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { guestOutcome, type ByteString, type RuntimeTrace } from "../../handoffs/guest-transaction";

const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const entry = "token_mint_burn.star";
const script = "call_token_mint";
const sourcePath = `starstream-to-wasm/tests/inputs/${entry}`;
const repository = resolve(packageDirectory, "../..");

type Input = { source: ByteString; entry_path: string; test_name: string };

function observeNative(source: ByteString) {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ??
    join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--embedded-test"], {
    stdin: Buffer.from(JSON.stringify({
      protocol: "kink-implementation/6",
      inputs: { source, entry_path: entry, script_name: script, scalar_events: true, utxo_outputs: true },
    })),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  const answer = parseExactJson(result.stdout.toString()) as {
    end: string;
    cells: { outcome: string; utxo_outputs?: unknown[] };
  };
  strictEqual(answer.end, "final");
  strictEqual(answer.cells.outcome, "returned");
  const outputs = answer.cells.utxo_outputs;
  ok(Array.isArray(outputs), "Native adapter did not expose the UTXO outputs");
  strictEqual(outputs.length, 0, "The pinned native assertion requires zero UTXO outputs");
  return outputs.length;
}

async function observeKrs(source: ByteString) {
  const graph = await loadFixtureGraph({
    source, entry_path: entry, fixture_paths: [], fixture_sources: [], workspace: false,
  });
  const result = invokeExport(elaborateGraph(graph), { contract: entry, name: script, arguments: [] });
  const outcome = guestOutcome(result);
  if (result.class !== "finished" || !("Returned" in outcome)) {
    throw new Error(`KRS invocation did not return (${result.reason ?? result.class})`);
  }
  const { trace } = result.cells.guest as { trace: RuntimeTrace };
  return trace.instance_events.filter(event => "Create" in event).length;
}

const request = (await Bun.stdin.json()) as { protocol: string; inputs: Input };
strictEqual(request.protocol, "kink-implementation/6");
strictEqual(request.inputs.entry_path, entry);
strictEqual(request.inputs.test_name, script);
const original = Bun.spawnSync(["git", "show", `${revision}:${sourcePath}`], { cwd: repository });
if (original.exitCode !== 0) throw new Error(original.stderr.toString().trim());
const { source } = request.inputs;
deepStrictEqual(Buffer.from(source.$hex, "hex"), Buffer.from(original.stdout));
const outputCount = Bun.argv[2] === "--native" ? observeNative(source) : await observeKrs(source);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify({ outputCount }) }, readings: [] }));
