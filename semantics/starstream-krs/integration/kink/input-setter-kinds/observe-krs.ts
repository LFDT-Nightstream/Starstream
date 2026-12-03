import { isDeepStrictEqual } from "node:util";
import { runDefinition } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { guestTrace, type ByteString } from "../handoffs/guest-transaction";

type ResourceName = "Holder" | "MyToken";
type Input = { source: ByteString; utxo: ResourceName; token: ResourceName };

const entry_path = "holder-and-token.star";
const resources = {
  Holder: { declaration: { Declared: { module: entry_path, kind: "Utxo", name: "Holder" } }, storage: {} },
  MyToken: { declaration: { Declared: { module: entry_path, kind: "Token", name: "MyToken" } }, storage: { count: 0 } },
} as const;

async function observe({ source, utxo, token }: Input) {
  const artifact = elaborateGraph(await loadFixtureGraph({
    source, entry_path, workspace: false, fixture_paths: [], fixture_sources: [],
  }));
  const snapshot = resources[utxo];
  const tokenInput = resources[token];
  const end = runDefinition("starstream-interpret", "run",
    "--input", `PGM=${JSON.stringify(artifact)}`,
    "--input", `ENTRY=${JSON.stringify(entry_path)}`,
    "--input", "ACTIONS=[]",
    "--input", `HYDRATED=${JSON.stringify([{ Snapshot: {
      id: 0, resource: snapshot.declaration, point: 1, storage: snapshot.storage, arguments: [], locals: {},
    } }])}`,
    "--input", `TOKEN_INPUTS=${JSON.stringify([{ Declared: {
      id: 0, declaration: tokenInput.declaration, storage: tokenInput.storage, owner: { Attached: { utxo: 0 } },
    } }])}`,
  );
  const trace = guestTrace(end);
  if (trace.application_events.length) throw new Error("Input preparation produced an application event");
  const loaded = trace.instance_events.map((event) => {
    if ("Load" in event && utxo === "Holder" && isDeepStrictEqual(event.Load.resource, snapshot.declaration)) return "Holder";
    if ("DeclaredTokenLoaded" in event && token === "MyToken" &&
        isDeepStrictEqual(event.DeclaredTokenLoaded.declaration, tokenInput.declaration)) return "MyToken";
    throw new Error(`Unexpected input preparation event ${JSON.stringify(event)}`);
  });

  if (utxo === "Holder" && token === "MyToken") {
    if (end.class !== "finished" || end.cells.outcome !== "completed" ||
        loaded.length !== 2 || !loaded.includes("Holder") || !loaded.includes("MyToken")) {
      throw new Error(`Typed input pair failed to prepare (${end.reason ?? end.class})`);
    }
    return { admission: "Prepared", reason: "" };
  }

  const reason = utxo === "MyToken" ? "invalid-resource-storage" : "invalid-token-input";
  if (end.class !== "refused" || end.reason !== reason) {
    throw new Error(`Expected input preparation refusal ${reason} (${end.reason ?? end.class})`);
  }
  return { admission: "WrongSetterKind", reason };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
console.log(JSON.stringify({ end: "final", cells: await observe(inputs), readings: [] }));
