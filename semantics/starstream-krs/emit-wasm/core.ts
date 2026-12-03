import { parseArgs } from "node:util";
import { parseExactJson, runDefinition } from "../krs-run";
import { renderCoreWat, type CoreWasmModule } from "./core-wat";

export function lowerCoreModule(graph: unknown, entry: string, checkOverflows = true): CoreWasmModule {
  const result = runDefinition("starstream-emit-wasm", "core",
    "--input", `PGM=${JSON.stringify(graph)}`,
    "--input", `ENTRY=${JSON.stringify(entry)}`,
    "--input", `CHECK_OVERFLOWS=${checkOverflows}`,
  );
  const artifact = result.cells.artifact;
  if (result.class === "finished" && typeof artifact === "object" && artifact !== null && "Emitted" in artifact) {
    return (artifact.Emitted as { module: CoreWasmModule }).module;
  }
  throw new Error(`Core Wasm lowering for ${entry}: ${result.reason ?? result.class}`);
}

if (import.meta.main) {
  const { values } = parseArgs({
    options: {
      entry: { type: "string" },
      wat: { type: "boolean" },
      "wrap-overflows": { type: "boolean" },
    },
  });
  if (!values.entry) throw new Error("Expected --entry <checked contract>");
  const graph = parseExactJson(await Bun.stdin.text());
  const artifact = lowerCoreModule(graph, values.entry, !values["wrap-overflows"]);
  await Bun.write(Bun.stdout, values.wat ? renderCoreWat(artifact) : JSON.stringify(artifact, null, 2) + "\n");
}
