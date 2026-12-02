import { join } from "node:path";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../run";
import { nativeDiagnosticCategory, observeNativeCheck } from "../../../native-diagnostic";

type SingleFileInput = Pick<WorkspaceFixture, "source" | "entry_path"> & Partial<WorkspaceFixture>;
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: SingleFileInput };
if (protocol !== "kink-implementation/6") throw new Error("Expected a KINK checker request");
const expected = await Bun.file(join(import.meta.dir, "cases", inputs.entry_path)).text();
const source = Buffer.from(inputs.source.$hex, "hex").toString();
if (source !== expected || inputs.workspace || inputs.fixture_paths?.length || inputs.fixture_sources?.length) {
  throw new Error("Expected the exact pinned checker source");
}
let diagnostic: string;
if (Bun.argv[2] === "--native") {
  const answer = observeNativeCheck(source, inputs.entry_path);
  diagnostic = answer.end === "final" ? "accepted" : nativeDiagnosticCategory(answer, {
    E0001: "unbound-name",
    E0012: "type-already-defined",
    E0035: "unknown-import-package",
    E0036: "unknown-import-interface",
    E0037: "unknown-import-function",
    E0039: "runtime-required",
    E0063: "duplicate-module-namespace",
  });
} else {
  const catalog = await Bun.file(join(import.meta.dir, "../combined.json")).json();
  const checked = checkGraph(await loadFixtureGraph({
    entry_path: inputs.entry_path, source: inputs.source, workspace: false, fixture_paths: [], fixture_sources: [],
  }), catalog);
  if (checked.class === "finished" && checked.cells.outcome === "completed" && checked.cells.typed_module_graph) {
    diagnostic = "accepted";
  } else if (checked.class === "refused" && checked.cells.outcome === "rejected" && checked.reason) {
    diagnostic = checked.reason;
  } else {
    throw new Error(`Checker comparison unavailable (${checked.reason ?? checked.class})`);
  }
}
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
