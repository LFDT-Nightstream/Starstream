import assert from "node:assert/strict";
import { join } from "node:path";
import { parseExactJson, runDefinition } from "../../../../krs-run";
import { interpretProgram } from "../../../../interpret/run";
import { assertU64TokenEvent, entry, mintAndBurn } from "../../../../interpret/kink/token-host-mint/fixture";
import { amount, burn, event, id, token } from "../../../../interpret/kink/token-load-burn/fixture";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { componentEventName, type EventDeclaration } from "../../../../typed-ast/event";
import { nativePaths, pin, provenance, repository } from "./provenance";

type Selector = "my_mint" | "load" | "call_token_mint";
type ByteString = { $hex: string };
type ApplicationEvent = { abi: string; name: string; values: unknown[] };
type MintObservation = {
  storage: { total: number };
  burn: { ty: string; value: unknown };
  events: ApplicationEvent[];
  utxo_outputs: number;
};
type LoadReceipt = { id: number; index: number; declaration: typeof token; storage: { total: number }; owner: string };
type Guest = {
  k: unknown;
  effect_scopes: unknown[];
  resources: { tokens: unknown };
  trace: {
    application_events: { Emit: { process: unknown; declaration: EventDeclaration; values: unknown[] } }[];
    instance_events: { Create?: unknown; DeclaredTokenLoaded?: LoadReceipt; Enter?: {
      process: unknown; target: typeof burn; arguments: unknown[];
    } }[];
  };
};

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: ByteString; entry_path: string; test_name: Selector };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entry);
const selector = inputs.test_name;
assert.ok(selector === "my_mint" || selector === "load" || selector === "call_token_mint");
const source = Buffer.from(inputs.source.$hex, "hex");
const file = `starstream-to-wasm/tests/inputs/${entry}`;
const pinned = Bun.spawnSync(["git", "-C", repository, "show", `${pin}:${file}`]);
assert.equal(pinned.exitCode, 0, pinned.stderr.toString());
assert.deepEqual(source, pinned.stdout, file);

function run(command: string[], stdin: Buffer): unknown {
  const child = Bun.spawnSync(command, { stdin, stdout: "pipe", stderr: "pipe" });
  assert.equal(child.exitCode, 0, child.stderr.toString());
  return parseExactJson(child.stdout.toString());
}

async function native() {
  const directory = Bun.env.STARSTREAM_COMPLETION_TOKEN_MINT_LOAD_ORACLES;
  assert.ok(directory, "Set STARSTREAM_COMPLETION_TOKEN_MINT_LOAD_ORACLES to the attested observer directory");
  const record = await Bun.file(join(directory, "provenance.json")).json();
  assert.deepEqual(record, await provenance(directory), "Token observers must come from the completion-target build");
  const observers = nativePaths(directory);

  if (selector === "my_mint") return run([observers.mint], source) as MintObservation;
  if (selector === "call_token_mint") {
    const answer = run([observers.mint, "--script"], source) as { outcome: string; events: ApplicationEvent[] };
    assert.equal(answer.outcome, "returned");
    // The existing script observer validates the physically empty output list before returning.
    return { ...answer, outputs_empty: true };
  }
  const request = { protocol, inputs: { source: inputs.source, total: amount } };
  const answer = run([observers.load], Buffer.from(JSON.stringify(request))) as {
    end: string;
    cells: {
      storage: { total: number };
      amount: number;
      events: { abi: string; name: string; amount: number }[];
      cleanup: {
        host_resources_empty: boolean; outputs_empty: boolean; instance_stack_empty: boolean; effect_stack_empty: boolean;
      };
    };
  };
  assert.equal(answer.end, "final");
  const { storage, amount: value, events, cleanup } = answer.cells;
  assert.deepEqual(cleanup, {
    host_resources_empty: true, outputs_empty: true, instance_stack_empty: true, effect_stack_empty: true,
  });
  return { storage, burn: { ty: "U64", value }, events: events.map(({ abi, name, amount }) =>
    ({ abi, name, values: [amount] })), outputs_empty: cleanup.outputs_empty };
}

async function checked() {
  const graph = elaborateGraph(await loadFixtureGraph({
    source: inputs.source, entry_path: entry, fixture_paths: [], fixture_sources: [], workspace: false,
  }));

  if (selector === "my_mint") {
    const request = { protocol, inputs: { program: graph, entry, invocations: mintAndBurn } };
    const adapter = join(import.meta.dir, "../../../../interpret/kink/token-host-mint/observe.ts");
    const answer = run([process.execPath, adapter], Buffer.from(JSON.stringify(request))) as {
      end: string; cells: { observations: string[] };
    };
    assert.equal(answer.end, "final");
    assert.equal(answer.cells.observations.length, 1);
    return parseExactJson(answer.cells.observations[0]) as MintObservation;
  }

  const loaded = { id, declaration: token, storage: { total: amount }, owner: "Detached" };
  const output = selector === "load"
    ? runDefinition("starstream-interpret", "run",
      "--input", `PGM=${JSON.stringify(graph)}`, "--input", `ENTRY=${JSON.stringify(entry)}`,
      "--input", `ACTIONS=${JSON.stringify([{ BurnToken: { id, target: burn, arguments: [] } }])}`,
      "--input", `TOKEN_INPUTS=${JSON.stringify([{ Declared: loaded }])}`)
    : interpretProgram(graph, [{ CallExport: { name: "call_token_mint", arguments: [] } }], entry);
  assert.equal(output.class, "finished", output.reason);
  assert.equal(output.cells.outcome, "completed");
  assert.deepEqual(output.cells.invocations, []);
  const guest = output.cells.guest as Guest;
  assert.deepEqual(guest.k, { $seq: [] });
  assert.deepEqual(guest.effect_scopes, []);
  const { instance_events: trace, application_events: emitted } = guest.trace;
  const utxo_outputs = trace.filter(({ Create }) => Create !== undefined).length;
  const events = emitted.map(({ Emit }) => {
    assert.deepEqual(Emit.declaration, event);
    assertU64TokenEvent(graph, Emit.declaration);
    assert.equal(Emit.values.length, 1);
    return { ...componentEventName(Emit.declaration), values: Emit.values };
  });
  const { Returned } = output.cells.guest_outcome as { Returned: { ty: string; value: unknown; resources: unknown } };
  assert.deepEqual(Returned.resources, {});
  if (selector === "call_token_mint") {
    assert.deepEqual(Returned, { ty: "Unit", value: "Unit", resources: {} });
    return { outcome: "returned", events, outputs_empty: utxo_outputs === 0 };
  }

  const receipts = trace.flatMap(({ DeclaredTokenLoaded }) => DeclaredTokenLoaded ? [DeclaredTokenLoaded] : []);
  assert.deepEqual(receipts, [{ ...loaded, index: 0 }]);
  const tokenProcess = { Token: { id } };
  assert.deepEqual(trace.flatMap(({ Enter }) => Enter ? [Enter] : []), [{ process: tokenProcess, target: burn, arguments: [] }]);
  assert.deepEqual(emitted.map(({ Emit }) => Emit.process), [tokenProcess]);
  assert.deepEqual(guest.resources.tokens, { [id]: { Burned: { index: 0, declaration: token } } });
  return { storage: receipts[0].storage, burn: { ty: Returned.ty, value: Returned.value }, events, outputs_empty: utxo_outputs === 0 };
}

const observation = Bun.argv[2] === "--native" ? await native() : await checked();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(observation) }, readings: [] }));
