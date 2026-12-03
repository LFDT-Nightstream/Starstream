import { deepStrictEqual, strictEqual } from "node:assert";
import { interpretProgram } from "../../run";
import { parseExactJson } from "../../../krs-run";
import { componentEventName, type EventDeclaration } from "../../../typed-ast/event";
import { assertU64TokenEvent, burnTarget, declaration, entry, mintAndBurn, nativeOracle, pinnedSource } from "./fixture";

type Observation = {
  storage: { total: unknown };
  burn: { ty: string; value: unknown };
  events: { abi: string; name: string; values: unknown[] }[];
  utxo_outputs: number;
};
type Inputs = { program: unknown; entry: string; invocations: unknown[] };
type TokenProcess = { Token: { id: number } };
type MintReceipt = {
  id: number; index: number; declaration: ReturnType<typeof declaration>;
  storage: Observation["storage"]; owner: string;
};
type InstanceEvent = {
  Create?: unknown;
  Enter?: { process: TokenProcess; target: ReturnType<typeof declaration> };
  HostTokenMinted?: MintReceipt;
};
type ApplicationEvent = { Emit: { process: TokenProcess; declaration: EventDeclaration; values: unknown[] } };

function observeNative(): Observation {
  const executable = Bun.env.STARSTREAM_NATIVE_HOST_TOKEN_MINT_ORACLE ?? nativeOracle;
  const result = Bun.spawnSync([executable], { stdin: pinnedSource(), stdout: "pipe", stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString() || `Could not run ${executable}`);
  return parseExactJson(result.stdout.toString()) as Observation;
}

function observeGuest(inputs: Inputs): Observation {
  const end = interpretProgram(inputs.program, inputs.invocations, inputs.entry);
  if (end.class !== "finished" || end.cells.outcome !== "completed") {
    throw new Error(`Host token sequence ended with ${end.class}: ${end.reason ?? end.cells.outcome}`);
  }
  const { Returned } = end.cells.guest_outcome as { Returned: {
    ty: string; value: unknown; resources: Record<string, unknown>;
  } };
  const { k, effect_scopes, trace } = end.cells.guest as {
    k: unknown; effect_scopes: unknown[];
    trace: { instance_events: InstanceEvent[]; application_events: ApplicationEvent[] };
  };
  deepStrictEqual(end.cells.invocations, []);
  deepStrictEqual(k, { $seq: [] });
  deepStrictEqual(effect_scopes, []);
  deepStrictEqual(Returned.resources, {});
  const receipts = trace.instance_events.flatMap(({ HostTokenMinted }) => HostTokenMinted ? [HostTokenMinted] : []);
  strictEqual(receipts.length, 1);
  const [receipt] = receipts;
  const token = declaration("Token", "MyToken");
  deepStrictEqual(receipt.declaration, token);
  strictEqual(receipt.owner, "Detached");

  const process = { Token: { id: receipt.id } };
  const checkpoint = trace.instance_events.findIndex(({ HostTokenMinted }) => HostTokenMinted === receipt);
  const burn = trace.instance_events.findIndex(({ Enter }) => Enter?.target.Declared.kind === "TokenBurn");
  if (burn <= checkpoint) throw new Error("Expected the host mint receipt before the burn call");
  deepStrictEqual(trace.instance_events[burn].Enter, { process, target: burnTarget, arguments: [] });

  return {
    storage: receipt.storage,
    burn: { ty: Returned.ty, value: Returned.value },
    events: trace.application_events.map(({ Emit }) => {
      deepStrictEqual(Emit.process, process);
      assertU64TokenEvent(inputs.program, Emit.declaration);
      strictEqual(Emit.values.length, 1);
      return { ...componentEventName(Emit.declaration), values: Emit.values };
    }),
    utxo_outputs: trace.instance_events.filter((event) => "Create" in event).length,
  };
}

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: Inputs };
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.entry, entry);
deepStrictEqual(inputs.invocations, mintAndBurn);
const observed = Bun.argv.includes("--native") ? observeNative() : observeGuest(inputs);
const { storage, burn, events, utxo_outputs } = observed;
const observations = [
  JSON.stringify({ storage, burn: { ty: burn.ty, value: burn.value }, events: events.map(({ abi, name, values }) =>
    ({ abi, name, values })), utxo_outputs }),
];
console.log(JSON.stringify({ end: "final", cells: { observations }, readings: [] }));
