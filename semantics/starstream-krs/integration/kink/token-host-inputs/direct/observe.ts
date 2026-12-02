import { deepStrictEqual, strictEqual } from "node:assert";
import { join, resolve } from "node:path";
import { interpretProgram } from "../../../../interpret/run";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { componentEventName, eventIdentity, eventIdentityKey, type CheckedEvent, type EventDeclaration } from "../../../../typed-ast/event";
import { type ByteString } from "../../handoffs/guest-transaction";

type Inputs = { source: ByteString; entry_path: string; script_name: "move_token" | "attach_any" };
type Request = { protocol: string; inputs: Inputs };
type Observation = { outcome: string; events: { Event: { name: string; values: unknown[] } }[] };
type EventDefinition = CheckedEvent<{ Parameter: { ty: string } }>;
type CheckedGraph = {
  Modules: { modules: { Module: { id: string; program: { Definitions: { definitions: unknown[] } } } }[] };
};
type GuestEmission = { Emit: { process: unknown; declaration: EventDeclaration; values: unknown[] } };
type Transfer = { id: number; index: number; process: unknown };
type InstanceEvent = {
  TokenCallbackEntered?: { caller: unknown; id: number; index: number; operation: string; utxo: number };
  TokenAttached?: Transfer & { destination: number };
  TokenDetached?: Transfer & { source: number };
};
type Guest = {
  k: unknown;
  effect_scopes: unknown[];
  resources: { tokens: unknown };
  trace: { instance_events: InstanceEvent[]; application_events: GuestEmission[] };
};
type Result = { Returned: {
  ty: unknown; value: unknown; resources: Record<string, { Live: { point: number; resource: unknown; storage: unknown } }>;
} };

const entry = "token_attach.star";
const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repo = resolve(packageDirectory, "../..");

function validate({ protocol, inputs }: Request) {
  strictEqual(protocol, "kink-implementation/6");
  strictEqual(inputs.entry_path, entry);
  if (inputs.script_name !== "move_token" && inputs.script_name !== "attach_any") {
    throw new Error(`Unsupported original token script ${inputs.script_name}`);
  }
  const original = Bun.spawnSync(["git", "show", `${revision}:starstream-to-wasm/tests/inputs/${entry}`], { cwd: repo });
  if (original.exitCode !== 0) throw new Error(original.stderr.toString());
  deepStrictEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(original.stdout));
}

function native(request: Request): Observation {
  const executable = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const run = Bun.spawnSync([executable, "--token-host-inputs"], {
    stdin: Buffer.from(JSON.stringify(request)), stdout: "pipe", stderr: "pipe",
  });
  if (run.exitCode !== 0) throw new Error(run.stderr.toString() || `Could not run ${executable}`);
  const response = parseExactJson(run.stdout.toString()) as Observation | { end: string; cells: Observation };
  if ("end" in response) {
    strictEqual(response.end, "final");
    return response.cells;
  }
  return response;
}

function declaration(kind: string, name: string) {
  return { Declared: { module: entry, kind, name } };
}

async function krs(inputs: Inputs): Promise<Observation> {
  const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
  const checked = elaborateGraph(graph) as CheckedGraph;
  const definitions = checked.Modules.modules.flatMap(({ Module }) => Module.program.Definitions.definitions);
  const eventsById = new Map(definitions.filter((definition): definition is EventDefinition =>
    typeof definition === "object" && definition !== null && "Event" in definition)
    .map(({ Event }) => [eventIdentityKey(Event.declaration), Event.parameters.map(({ Parameter }) => Parameter.ty)]));
  const script = inputs.script_name;
  const hostMint = script === "attach_any";
  const holder = declaration("Utxo", "Holder");
  const token = declaration("Token", "MyToken");
  const constructor = declaration("Constructor", "Holder::new");
  const mint = declaration("TokenMint", "MyToken::my_mint");
  const target = declaration("Coordinator", script);
  const tokenId = 0;
  const tokenProcess = { Token: { id: tokenId } };
  const coordinator = { Coordinator: { id: 0, declaration: target } };
  // These runs start with empty UTXO and token stores. Check the actual returned IDs below.
  const holders = (hostMint ? [0] : [0, 1]).map((id) => ({ Handle: { id, resource: holder } }));
  const scriptArguments = [...(hostMint ? [{ TokenHandle: { id: tokenId } }] : []), ...holders];
  const end = interpretProgram(checked, [
    ...(hostMint ? [{ MintToken: { target: mint, arguments: [] } }] : []),
    ...holders.map(() => ({ ConstructResource: { target: constructor, arguments: [] } })),
    { CallExport: { name: script, arguments: scriptArguments } },
  ], entry);

  strictEqual(end.class, "finished");
  strictEqual(end.cells.outcome, "completed");
  const returned = (end.cells.guest_outcome as Result).Returned;
  strictEqual(returned.ty, "Unit");
  strictEqual(returned.value, "Unit");
  const results = end.cells.resource_call_results as Result[];
  strictEqual(results.length, holders.length);
  for (const [index, result] of results.entries()) {
    deepStrictEqual(result.Returned.ty, { Resource: { declaration: holder } });
    deepStrictEqual(result.Returned.value, holders[index]);
    const checkpoint = result.Returned.resources[holders[index].Handle.id].Live;
    strictEqual(checkpoint.point, 1);
    deepStrictEqual(checkpoint.resource, holder);
    deepStrictEqual(checkpoint.storage, {});
  }

  const guest = end.cells.guest as Guest;
  deepStrictEqual(end.cells.invocations, []);
  deepStrictEqual(guest.k, { $seq: [] });
  deepStrictEqual(guest.effect_scopes, []);
  const { instance_events: trace, application_events: applicationEvents } = guest.trace;
  const setup = [
    ...(hostMint ? [
      { Enter: { process: tokenProcess, target: mint, arguments: [] } },
      { TokenWrite: { id: tokenId, field: "attached", value: 0 } },
      { Return: { process: tokenProcess, ty: "Unit", value: "Unit" } },
      { HostTokenMinted: { id: tokenId, index: 0, declaration: token, storage: { attached: 0 }, owner: "Detached" } },
    ] : []),
    ...holders.flatMap(({ Handle: { id } }) => [
      { Enter: { process: { Utxo: { id } }, target: constructor, arguments: [] } },
      { Suspend: { handle: id, point: 1, methods: "End" } },
    ]),
    { Enter: { process: coordinator, target, arguments: scriptArguments } },
  ];
  deepStrictEqual(trace.slice(0, setup.length), setup);

  const destination = holders[holders.length - 1].Handle.id;
  const transferred = { id: tokenId, index: 0, process: coordinator };
  const attach = (utxo: number) => ({ TokenAttached: { ...transferred, destination: utxo } });
  const detach = (utxo: number) => ({ TokenDetached: { ...transferred, source: utxo } });
  const transfers = hostMint ? [attach(destination)] : [attach(0), detach(0), attach(destination)];
  deepStrictEqual(trace.filter(({ TokenAttached, TokenDetached }) => TokenAttached || TokenDetached), transfers);
  const callbacks = transfers.map((transfer) => ({
    caller: coordinator, id: tokenId, index: 0,
    operation: "TokenAttached" in transfer ? "Attach" : "Detach",
    utxo: "TokenAttached" in transfer ? transfer.TokenAttached.destination : transfer.TokenDetached.source,
  }));
  deepStrictEqual(trace.flatMap(({ TokenCallbackEntered }) => TokenCallbackEntered ? [TokenCallbackEntered] : []), callbacks);
  deepStrictEqual(guest.resources.tokens, {
    [tokenId]: { Declared: { index: 0, declaration: token, storage: { attached: 1 }, owner: { Attached: { utxo: destination } } } },
  });

  const events = applicationEvents.map(({ Emit }) => {
    deepStrictEqual(Emit.process, tokenProcess);
    strictEqual(eventIdentity(Emit.declaration).module, entry);
    const { abi, name } = componentEventName(Emit.declaration);
    strictEqual(abi, "my-token-events");
    deepStrictEqual(eventsById.get(eventIdentityKey(Emit.declaration)), ["U64"]);
    strictEqual(Emit.values.length, 1);
    return { Event: { name, values: Emit.values } };
  });
  return { outcome: "returned", events };
}

const request = parseExactJson(await Bun.stdin.text()) as Request;
validate(request);
const cells = Bun.argv[2] === "--native" ? native(request) : await krs(request.inputs);
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
