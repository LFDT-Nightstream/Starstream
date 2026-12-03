import { join } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../typecheck/run";
import { eventIdentity, type EventDeclaration } from "../../../typed-ast/event";
import { guestOutcome, type ByteString } from "../handoffs/guest-transaction";

type Inputs = {
  source: ByteString;
  entry_path: string;
  script_name: "move_token" | "attach_any";
};
type GuestEmission = {
  Emit: {
    process: { Token?: { id: number } };
    declaration: EventDeclaration;
    values: unknown[];
  };
};
type Guest = { effect_scopes: unknown[]; trace: { application_events: GuestEmission[] } };

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");

function native() {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const child = Bun.spawnSync([oracle, "--token-host-inputs"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs })), stdout: "pipe", stderr: "pipe",
  });
  if (child.exitCode !== 0) throw new Error(child.stderr.toString());
  return parseExactJson(child.stdout.toString());
}

async function krs() {
  const { entry_path: entry, script_name: script } = inputs;
  if (script !== "move_token" && script !== "attach_any") throw new Error("Unsupported token input script");
  const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
  const checked = checkGraph(graph);
  if (checked.class !== "finished" || checked.cells.outcome !== "completed") {
    throw new Error(`The token fixture failed checking (${checked.reason ?? checked.class})`);
  }

  const holder = { Declared: { module: entry, kind: "Utxo", name: "Holder" } };
  const ids = script === "move_token" ? [7, 8] : [8];
  const hydrated = ids.map((id) => ({
    Snapshot: { id, resource: holder, point: 1, storage: {}, arguments: [], locals: {} },
  }));
  const token = {
    Declared: {
      id: 12, declaration: { Declared: { module: entry, kind: "Token", name: "MyToken" } },
      storage: { attached: 0 }, owner: "Detached",
    },
  };
  const argumentsForCall = ids.map((id) => ({ Handle: { id, resource: holder } }));
  const end = invokeExport(checked.cells.typed_module_graph, {
    contract: entry, name: script, hydrated,
    tokens: script === "attach_any" ? [token] : [],
    arguments: script === "attach_any" ? [{ TokenHandle: { id: 12 } }, ...argumentsForCall] : argumentsForCall,
  });
  const outcome = guestOutcome(end);
  const guest = end.cells.guest as Guest;
  if (end.class !== "finished" || end.cells.outcome !== "completed" ||
      !("Returned" in outcome) || guest.effect_scopes.length !== 0) {
    throw new Error(`The token script did not complete with its effect scopes closed (${end.reason ?? end.class})`);
  }
  const events = guest.trace.application_events.map(({ Emit: { process, declaration, values } }) => {
    const { module, name } = eventIdentity(declaration);
    if (!process.Token || module !== entry || values.length !== 1) {
      throw new Error(`Unexpected guest token event ${name}`);
    }
    return { Event: { name: name.toLowerCase(), values } };
  });
  return { outcome: "returned", events };
}

const cells = Bun.argv[2] === "--native" ? native() : await krs();
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
