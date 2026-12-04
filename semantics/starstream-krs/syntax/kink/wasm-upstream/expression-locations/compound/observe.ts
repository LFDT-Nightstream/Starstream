import assert from "node:assert/strict";
import { join } from "node:path";
import { withWorkspaceFixture } from "../../../workspace-fixture";
import { nativeSnapshotSource } from "../../native-source-fixture";

type Mode = "native" | "krs";
type Owner = string | Record<string, string | number | null>;
type Range = [number, number];
type Envelope = {
  kind: string; operator: string | null; range: Range; path?: number[]; form?: string;
};
type Callable = { owner: Owner; leaves: Envelope[] };
export type Observation = Envelope & { owner: Owner };

export async function observeEnvelopes(bytes: Buffer, needsSha256lib: boolean, mode: Mode): Promise<Observation[]> {
  let callables: Callable[];
  if (mode === "native") {
    const oracle = Bun.env.STARSTREAM_NATIVE_EXPRESSION_LOCATIONS;
    assert.ok(oracle, "Set STARSTREAM_NATIVE_EXPRESSION_LOCATIONS to the frozen native observer");
    const fixture = await nativeSnapshotSource({ $hex: bytes.toString("hex") }, needsSha256lib,
      "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
    callables = await withWorkspaceFixture(fixture, (_root, entry) => {
      const result = Bun.spawnSync([oracle, "--compound-expression-envelopes", entry]);
      assert.equal(result.exitCode, 0, result.stderr.toString());
      return (JSON.parse(result.stdout.toString()) as { declarations: Callable[] }).declarations;
    });
  } else {
    const bridge = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
    const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
    assert.ok(bridge && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR");
    const result = Bun.spawnSync([bridge, ir, "input.star", "--compound-expression-envelopes"], { stdin: bytes });
    assert.equal(result.exitCode, 0, result.stderr.toString());
    callables = JSON.parse(result.stdout.toString()) as Callable[];
  }
  return callables.flatMap(({ owner, leaves }) => {
    const canonicalOwner = typeof owner === "string" ? owner : Object.fromEntries(
      Object.entries(owner).sort(([left], [right]) => left.localeCompare(right)));
    const paths = new Set<string>();
    for (const { range: [start, end], path } of leaves) {
      assert.ok(Number.isSafeInteger(start) && Number.isSafeInteger(end) && 0 <= start && start < end && end <= bytes.length);
      if (mode === "krs") {
        assert.ok(path && path.every(index => Number.isSafeInteger(index) && index >= 0));
        const identity = path.join(".");
        assert.ok(!paths.has(identity), "Repeated compound expression occurrence path");
        paths.add(identity);
      }
    }
    return leaves.map(leaf => ({ owner: canonicalOwner, ...leaf }));
  });
}

const parenthesized = new Set(["call", "method-call", "runtime", "raise", "emit", "disclose", "grouping", "tuple"]);
const closingParenthesis = ")".charCodeAt(0);
const adjacentDelimiters = new Set([")", ",", ";"].map((token) => token.charCodeAt(0)));

export function adjacentEnvelopes(bytes: Buffer, observations: Observation[]) {
  return observations
    .filter(({ kind, range: [, end] }) =>
      parenthesized.has(kind) && bytes[end - 1] === closingParenthesis && adjacentDelimiters.has(bytes[end]))
    .map(({ owner, kind, range }) => ({ owner, kind, range }))
    .sort((left, right) => left.range[0] - right.range[0] || left.range[1] - right.range[1]);
}

if (import.meta.main) {
  const { protocol, inputs } = await Bun.stdin.json() as {
    protocol: string; inputs: { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };
  };
  assert.equal(protocol, "kink-implementation/6");
  const mode = Bun.argv[2];
  assert.ok(mode === "native" || mode === "krs");
  const control = inputs.entry_path === "envelope-boundaries.star";
  const bytes = Buffer.from(inputs.source.$hex, "hex");
  if (control) {
    const fixture = await Bun.file(join(import.meta.dir, "fixtures/envelope-boundaries.star")).bytes();
    assert.deepEqual(bytes, Buffer.from(fixture));
  } else {
    const pins = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../qualified/SOURCES.toml")).text()) as {
      case: { id: string; sha256: string; needs_sha256lib?: boolean }[];
    };
    const pin = pins.case.find(({ id }) => id === inputs.entry_path);
    assert.ok(pin, "Expected a source from the native Wasm snapshot corpus");
    assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), pin.sha256);
    assert.equal(Boolean(inputs.needs_sha256lib), Boolean(pin.needs_sha256lib));
  }
  const observations = await observeEnvelopes(bytes, Boolean(inputs.needs_sha256lib), mode);
  const projected = adjacentEnvelopes(bytes, observations);
  if (control) {
    const cases = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "CONTROLS.toml")).text()) as {
      raw: Record<Mode, { owner: string; kind: string; range: Range }[]>;
    };
    assert.deepEqual(observations.map(({ owner, kind, range }) => ({ owner, kind, range })), cases.raw[mode]);
    assert.deepEqual(projected.map(({owner,kind}) => [owner,kind]), [
      ["adjacent", "call"], ["adjacent", "tuple"], ["adjacent", "grouping"], ["method", "method-call"],
    ]);
  }
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(projected) }, readings: [] }));
}
