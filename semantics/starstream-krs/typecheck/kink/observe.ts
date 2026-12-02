import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { runDefinition } from "../../krs-run";

type Request = { protocol: string; inputs: { pgm: { $text: string } } };

async function observe({ protocol, inputs }: Request) {
  if (protocol !== "kink-implementation/6" || typeof inputs.pgm?.$text !== "string") {
    throw new Error("Expected Starstream source in a KINK implementation request");
  }
  const directory = await mkdtemp(join(tmpdir(), "starstream-checked-artifact-"));
  try {
    const file = join(directory, "main.star");
    await Bun.write(file, inputs.pgm.$text);
    const result = runDefinition("starstream-typecheck", "main", file);
    if (result.class !== "finished" || result.cells.outcome !== "completed") {
      throw new Error(`The checker returned ${result.class} (${result.reason ?? result.cells.outcome})`);
    }
    return {
      end: "final",
      cells: { outcome: result.cells.outcome, typed_program: result.cells.typed_program },
      readings: [],
    };
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

try {
  const request = JSON.parse(await Bun.stdin.text()) as Request;
  console.log(JSON.stringify(await observe(request)));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
