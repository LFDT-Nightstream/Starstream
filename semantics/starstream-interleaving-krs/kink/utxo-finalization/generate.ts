import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { variants } from "./inputs";
import { fixture, handoff, language } from "./workspace";

const [
  { loadModuleGraph },
  { elaborateGraph },
  { interpretProgram },
  { guestOutcome, guestTrace },
] = await Promise.all([
  import(join(language, "syntax/module-graph.ts")),
  import(join(language, "typecheck/run.ts")),
  import(join(language, "interpret/run.ts")),
  import(join(handoff, "guest-transaction.ts")),
]);

const scratch = await mkdtemp(join(tmpdir(), "starstream-utxo-scan-input-"));
try {
  const path = join(scratch, fixture.entry);
  await Bun.write(path, fixture.source());
  const program = elaborateGraph(loadModuleGraph(path));
  const end = interpretProgram(program, [fixture.action], fixture.entry);
  assert.equal(end.class, "finished");
  assert.equal(end.cells.outcome, "completed");
  const outcome = guestOutcome(end);
  assert.ok("Returned" in outcome);

  const captured = {
    digest: fixture.digest,
    events: guestTrace(end).instance_events,
    resources: outcome.Returned.resources,
  };
  const generated = join(import.meta.dir, "generated");
  await mkdir(generated, { recursive: true });
  await Bun.write(join(generated, "guest.json"), JSON.stringify(captured, null, 2) + "\n");
  for (const [name, { start }] of Object.entries(variants(captured))) {
    await Bun.write(join(generated, name + ".json"), JSON.stringify(start, null, 2) + "\n");
  }
} finally {
  await rm(scratch, { recursive: true, force: true });
}
