import { deepStrictEqual } from "node:assert";
import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../starstream-krs/krs-run";

const protocol = "kink-implementation/6";
const source = join(import.meta.dir, "context.star");
const artifact = join(import.meta.dir, "cases/context.typed.json");
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");

type Invocation = { CallExport: { name: string; arguments: unknown[] } };
type HostReply =
  | { Result: { id: number; value: unknown } }
  | { Failed: { id: number; reason: string } };

function exactJsonValue(value: unknown): unknown {
  if (typeof value === "bigint") return JSON.rawJSON(value.toString());
  if (JSON.isRawJSON(value)) return value;
  if (typeof value === "object" && value !== null && "$int" in value && typeof (value as { $int: unknown }).$int === "string") {
    return JSON.rawJSON((value as { $int: string }).$int);
  }
  return value;
}

async function runNativeOracle(invocations: Invocation[], replies: HostReply[]) {
  const sourceHex = Buffer.from(await Bun.file(source).arrayBuffer()).toString("hex");
  const native = Bun.spawnSync([oracle], {
    stdin: Buffer.from(JSON.stringify({
      protocol,
      inputs: {
        source: { $hex: sourceHex },
        actions: invocations.map(({ CallExport: { name, arguments: args } }) => ({
          CallScript: { name, arguments: args.map(exactJsonValue) },
        })),
        host_replies: replies.map(reply => "Result" in reply
          ? { Result: { id: reply.Result.id, value: exactJsonValue(reply.Result.value) } }
          : reply),
        report_cardano: true,
        report_primary_utxos: true,
        report_trap_kind: true,
      },
    })),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (native.exitCode !== 0) throw new Error(native.stderr.toString().trim());
  return parseExactJson(native.stdout.toString()) as {
    end: string;
    reason?: string;
    cells?: { outcome: string; observations: string[]; consumed: HostReply[]; remaining: HostReply[]; trap_kind?: string; primary_utxos: number };
  };
}

const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { program: unknown; invocations: Invocation[]; replies: HostReply[] };
};
if (request.protocol !== protocol) throw new Error("Unsupported KINK implementation protocol");
const { inputs } = request;
deepStrictEqual(inputs.program, await Bun.file(artifact).json());

const native = await runNativeOracle(inputs.invocations, inputs.replies);

if (native.end === "could-not-apply" && native.reason?.startsWith("wrong arity for script ")) {
  console.log(JSON.stringify({
    end: "rejected",
    message: native.reason,
    readings: [],
  }));
} else {
  const cells = native.cells;
  if (native.end !== "final" || !cells || !(cells.outcome === "completed" ||
      (cells.outcome === "trap" && cells.trap_kind === "host-failure"))) {
    throw new Error(`Unexpected native result: ${native.reason ?? cells?.outcome}`);
  }
  if (cells.primary_utxos !== 0) throw new Error("Cardano scripts must not allocate UTXOs");
  const normalize = (reply: HostReply) => {
    if ("Failed" in reply) return reply;
    const value = exactJsonValue(reply.Result.value);
    return { Result: { id: reply.Result.id, value: JSON.stringify(value) } };
  };
  deepStrictEqual([...cells.consumed, ...cells.remaining].map(normalize), inputs.replies.map(normalize));
  const instanceEvents: unknown[] = [];
  let invocationIndex = 0;
  let replyIndex = 0;
  let lastResult: string | null = null;
  let openProcess: unknown = null;

  const ensureEntered = () => {
    if (openProcess !== null) return;
    const invocation = inputs.invocations[invocationIndex];
    if (!invocation) {
      throw new Error(`Native oracle emitted extra observations beyond ${inputs.invocations.length} invocations: ${JSON.stringify(native.cells?.observations)}`);
    }
    const declaration = { Declared: { module: "", kind: "Coordinator", name: invocation.CallExport.name } };
    openProcess = { Coordinator: { id: invocationIndex, declaration } };
    instanceEvents.push({ Enter: { process: openProcess, target: declaration, arguments: [] } });
  };

  let failed = false;
  for (const item of cells.observations) {
    if (failed) throw new Error("Observed execution after host failure");
    const hostMatch = /^host:starstream:std\/cardano:(.+)$/.exec(item);
    if (hostMatch) {
      ensureEntered();
      const reply = cells.consumed[replyIndex];
      if (!reply) {
        throw new Error(`Missing host reply #${replyIndex} for ${item}`);
      }
      instanceEvents.push({
        HostRequested: {
          process: openProcess,
          request: {
            Call: {
              id: replyIndex,
              function: {
                Wit: {
                  namespace: "starstream",
                  package: "std",
                  interface: "cardano",
                  name: hostMatch[1],
                },
              },
              arguments: [],
              result: "I64",
            },
          },
        },
      });
      instanceEvents.push({
        HostReplied: {
          process: openProcess,
          reply: "Failed" in reply ? reply : {
            Result: {
              id: reply.Result.id,
              value: exactJsonValue(reply.Result.value),
            },
          },
        },
      });
      if ("Failed" in reply) {
        failed = true;
        instanceEvents.push({ Trap: { process: openProcess, kind: "host-failure" } });
      }
      replyIndex += 1;
      continue;
    }

    const scriptMatch = /^script:([^:]+):i64:(-?\d+)$/.exec(item);
    if (scriptMatch) {
      ensureEntered();
      const [, name, rawVal] = scriptMatch;
      const expectedName = inputs.invocations[invocationIndex]?.CallExport.name;
      if (name !== expectedName) {
        throw new Error(`Expected script ${expectedName}, observed ${item}`);
      }
      instanceEvents.push({
        Return: {
          process: openProcess,
          ty: "I64",
          value: JSON.rawJSON(rawVal),
        },
      });
      lastResult = rawVal;
      invocationIndex += 1;
      openProcess = null;
      continue;
    }

    throw new Error(`Unexpected native observation: ${item}`);
  }

  if (replyIndex !== cells.consumed.length || failed !== (cells.outcome === "trap")) {
    throw new Error("Native host observations disagree with consumed replies or outcome");
  }
  if (!failed && (invocationIndex !== inputs.invocations.length || lastResult === null)) {
    throw new Error(`Expected ${inputs.invocations.length} script readings, observed ${JSON.stringify(native.cells.observations)}`);
  }

  console.log(JSON.stringify({
    end: "final",
    cells: {
      outcome: cells.outcome,
      reason: "",
      guest_outcome: failed
        ? { Trapped: { kind: "host-failure" } }
        : { Returned: { ty: "I64", value: JSON.rawJSON(lastResult!), resources: {} } },
      host_replies: cells.remaining,
      guest: { trace: { instance_events: instanceEvents } },
    },
    readings: [],
  }, (_, value) => typeof value === "bigint" ? JSON.rawJSON(String(value)) : value));
}
