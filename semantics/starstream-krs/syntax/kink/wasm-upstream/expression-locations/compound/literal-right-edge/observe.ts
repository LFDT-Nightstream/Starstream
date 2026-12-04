import assert from "node:assert/strict";
import { join } from "node:path";
import { observeEnvelopes, type Observation } from "../observe";

type Range = [number, number];
type Atom = { kind: "name" | "integer" | "boolean"; range: Range };
type Callable = { owner: string | object; leaves: Atom[] };
type Request = {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };
};

function observeAtoms(request: Request, mode: "native" | "krs"): Callable[] {
  const result = Bun.spawnSync([
    process.execPath, join(import.meta.dir, "../../observe.ts"), "--top-level-and-members",
    ...(mode === "native" ? ["--native"] : []),
  ], { stdin: Buffer.from(JSON.stringify(request)) });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const response = JSON.parse(result.stdout.toString()) as { cells: { diagnostic: string } };
  return JSON.parse(response.cells.diagnostic);
}

export function literalRightEdges(observations: Observation[], callables: Callable[]) {
  return observations.flatMap(({ owner, kind, operator, range }) => {
    if (kind !== "binary" || typeof owner !== "string") return [];
    const atoms = callables.filter((callable) => callable.owner === owner).flatMap(({ leaves }) => leaves);
    const inside = atoms.filter((atom) => range[0] <= atom.range[0] && atom.range[1] <= range[1]);
    const last = inside.sort((left, right) => left.range[1] - right.range[1]).at(-1);
    if (last?.kind !== "integer") return [];
    return [{ owner, operator, range, integer: last.range }];
  }).sort((left, right) => left.range[0] - right.range[0] || left.range[1] - right.range[1]);
}

if (import.meta.main) {
  const request: Request = await Bun.stdin.json();
  assert.equal(request.protocol, "kink-implementation/6");
  const mode = Bun.argv[2];
  assert.ok(mode === "native" || mode === "krs");
  const bytes = Buffer.from(request.inputs.source.$hex, "hex");
  const pins = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../../qualified/SOURCES.toml")).text()) as {
    case: { id: string; sha256: string; needs_sha256lib?: boolean }[];
  };
  const pin = pins.case.find(({ id }) => id === request.inputs.entry_path);
  assert.ok(pin, "Expected a source from the native Wasm snapshot corpus");
  assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), pin.sha256);
  assert.equal(Boolean(request.inputs.needs_sha256lib), Boolean(pin.needs_sha256lib));
  const observations = await observeEnvelopes(bytes, Boolean(pin.needs_sha256lib), mode);
  const selected = literalRightEdges(observations, observeAtoms(request, mode));
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(selected) }, readings: [] }));
}
