import { fileURLToPath } from "node:url";
import { ledgerRuntimeBindings } from "../../../../../starstream-ledger-krs/wit-bindings";
import { packageDirectory } from "../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

function cardanoBindings() {
  const path = Bun.env.STARSTREAM_CARDANO_WIT ??
    fileURLToPath(new URL("../../../../../../starstream-to-wasm/wit/cardano.wit", import.meta.url));
  const result = Bun.spawnSync([Bun.env.WASM_TOOLS ?? "wasm-tools", "component", "wit", path, "--json"]);
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const { packages, interfaces } = JSON.parse(result.stdout.toString());
  const cardano = packages.find(({ name }: { name: string }) => name === "starstream:std")?.interfaces.cardano;
  const signature = interfaces[cardano]?.functions["block-height"];
  if (signature?.kind !== "freestanding" || signature.params.length || signature.result !== "s64") {
    throw new Error("Unexpected native Cardano block-height signature");
  }

  return {
    "starstream:std/cardano#blockHeight": {
      Runtime: {
        function: { Wit: { namespace: "starstream", package: "std", interface: "cardano", name: "block-height" } },
        parameters: [],
        result: "I64",
      },
    },
  };
}

export function moduleDiagnosticBindings() {
  return { ...cardanoBindings(), ...ledgerRuntimeBindings() };
}

type Inputs = Omit<WorkspaceFixture, "entry_path"> & { entry_path?: string };

function nativeDiagnostics(request: string): unknown[] {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? `${packageDirectory}target/debug/starstream-native-oracle`;
  function observe(mode: string) {
    const result = Bun.spawnSync([oracle, mode], { stdin: Buffer.from(request) });
    if (result.exitCode !== 0) throw new Error(result.stderr.toString());
    return JSON.parse(result.stdout.toString());
  }
  if (observe("--graph-check").end === "final") return [];
  const answer = observe("--module-checker-facts");
  return answer.cells.diagnostics.slice(0, 1);
}

async function krsDiagnostics(inputs: Inputs): Promise<unknown[]> {
  const graph = await loadFixtureGraph({ ...inputs, entry_path: inputs.entry_path ?? "main.star" });
  const result = checkGraph(graph, moduleDiagnosticBindings());
  if (result.class === "finished" && result.cells.outcome === "completed") return [];
  const diagnostic = result.cells.module_diagnostic;
  if (result.class !== "refused" || result.cells.outcome !== "rejected" ||
      diagnostic === null || typeof diagnostic !== "object" || !("Import" in diagnostic)) {
    throw new Error(`Expected a module diagnostic, got ${result.class}/${result.reason ?? ""}`);
  }
  return [diagnostic];
}

if (import.meta.main) {
  const request = await Bun.stdin.text();
  const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: Inputs };
  if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
  const diagnostics = Bun.argv[2] === "--native" ? nativeDiagnostics(request) : await krsDiagnostics(inputs);
  console.log(JSON.stringify({ end: "final", cells: { diagnostics }, readings: [] }));
}
