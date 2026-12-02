import { parseExactJson, runDefinition } from "../krs-run";

export function interpretProgram(artifact: unknown, actions: unknown, entry?: string, replies: unknown = []) {
  const selection = entry === undefined ? [] : ["--input", `ENTRY=${JSON.stringify(entry)}`];
  return runDefinition("starstream-interpret", "run",
    "--input", `PGM=${JSON.stringify(artifact)}`,
    "--input", `ACTIONS=${JSON.stringify(actions)}`,
    "--input", `HOST_REPLIES=${JSON.stringify(replies)}`,
    ...selection);
}

if (import.meta.main) {
  const [, , first, selected, graphActions, ...extra] = Bun.argv;
  const entrySelected = first === "--entry";
  const rawActions = entrySelected ? graphActions : first;
  if (rawActions === undefined || extra.length > 0 || (!entrySelected && selected !== undefined)) {
    throw new Error("Usage: bun interpret/run.ts [--entry <module-id>] '<actions-json>' < typed-artifact.json");
  }
  const artifact = parseExactJson(await Bun.stdin.text());
  const end = interpretProgram(artifact, parseExactJson(rawActions), entrySelected ? selected : undefined);
  if (end.class !== "finished") throw new Error(`Interpretation ended with ${end.reason ?? end.class}`);
  if (end.cells.outcome === "awaiting-host") {
    console.log(JSON.stringify({ outcome: end.cells.outcome, guest: end.cells.guest,
      observations: end.cells.observations }, null, 2));
  } else {
    console.log(JSON.stringify({ outcome: end.cells.outcome, observations: end.cells.observations }, null, 2));
  }
}
