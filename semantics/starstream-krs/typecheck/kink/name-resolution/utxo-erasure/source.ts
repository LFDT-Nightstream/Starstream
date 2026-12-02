import { join } from "node:path";
import { readToml } from "../../../../kink-evidence";

type Program = { id: string; text?: string };

export async function original(name: string): Promise<{ id: string; source: string }> {
  const upstream = await readToml<{ program: Program[] }>(join(import.meta.dir, "../../upstream/FLOW.toml"));
  const id = `typecheck::tests::${name}`;
  const matching = upstream.program.filter(program => program.id === id);
  if (matching.length !== 1 || matching[0].text === undefined) throw Error(`Missing original source for ${id}`);
  return { id, source: matching[0].text };
}
