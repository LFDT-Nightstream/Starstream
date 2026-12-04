import assert from "node:assert/strict";
import { join } from "node:path";
import { withWorkspaceFixture } from "../../../workspace-fixture";
import { nativeSnapshotSource } from "../../native-source-fixture";
import { observePaths, projectPaths } from "../qualified/observe";

type Range = [number, number];
type Mode = "native" | "krs";
type Atom = { kind: string; value: string | boolean; range: Range; expression?: Range; path?: number[] };
type Body = { owner: string | Record<string, string | number | null>; leaves: Atom[] };
type Inputs = { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };

async function readAtoms(inputs: Inputs, bytes: Buffer, mode: Mode): Promise<Body[]> {
  if (mode === "native") {
    const executable = Bun.env.STARSTREAM_NATIVE_EXPRESSION_LOCATIONS;
    assert.ok(executable, "Set STARSTREAM_NATIVE_EXPRESSION_LOCATIONS to the frozen native observer");
    const fixture = await nativeSnapshotSource(inputs.source, Boolean(inputs.needs_sha256lib),
      "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
    return withWorkspaceFixture(fixture, (_root, entry) =>
      ["--top-level-and-members", "--token-bodies"].flatMap((flag) => {
        const result = Bun.spawnSync([executable, flag, entry]);
        assert.equal(result.exitCode, 0, result.stderr.toString());
        return (JSON.parse(result.stdout.toString()) as { declarations: Body[] }).declarations;
      }));
  }

  const executable = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  assert.ok(executable && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR");
  return ["--top-level-and-member-expression-leaves", "--token-expression-leaves"].flatMap((flag) => {
    const result = Bun.spawnSync([executable, ir, inputs.entry_path, flag], { stdin: bytes });
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString()) as Body[];
  });
}

const delimiters = new Set([".", ")", ";", ","].map((token) => token.charCodeAt(0)));

function selectReads(bytes: Buffer, bodies: Body[], mode: Mode) {
  const decoder = new TextDecoder("utf-8", { fatal: true });
  return bodies.flatMap(({ owner, leaves }) => {
    const canonicalOwner = typeof owner === "string" ? owner : Object.fromEntries(
      Object.entries(owner).sort(([left], [right]) => left.localeCompare(right)));
    return leaves.filter(({ kind, range: [, end] }) => kind === "name" && delimiters.has(bytes[end]))
      .map(({ value, range: identifier, expression, path }) => {
        const [start, end] = identifier;
        assert.ok(Number.isSafeInteger(start) && Number.isSafeInteger(end) && 0 <= start && start < end);
        assert.equal(decoder.decode(bytes.subarray(start, end)), value);
        const range = mode === "native" ? expression : identifier;
        assert.ok(range, "Expected the native expression wrapper range");
        assert.ok(range[0] >= 0 && range[0] <= start && range[1] >= end && range[1] <= bytes.length);
        if (mode === "krs") {
          assert.ok(path && path.every((index) => Number.isSafeInteger(index) && index >= 0));
        }
        return { owner: canonicalOwner, spelling: value, identifier, range };
      });
  }).sort((left, right) => left.identifier[0] - right.identifier[0]);
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
const bytes = Buffer.from(inputs.source.$hex, "hex");
const inventory = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../qualified/SOURCES.toml")).text()) as {
  case: { id: string; sha256: string; needs_sha256lib?: boolean }[];
};
const pin = inventory.case.find(({ id }) => id === inputs.entry_path);
assert.ok(pin, "Expected a source from the native Wasm snapshot corpus");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), pin.sha256);
assert.equal(Boolean(inputs.needs_sha256lib), Boolean(pin.needs_sha256lib));

const bare = selectReads(bytes, await readAtoms(inputs, bytes, mode), mode);
const envelopes = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../qualified/ENVELOPES.toml")).text()) as {
  difference: { fixture: string; owner: string; kind: string; qualified: string; native: Range; krs: Range }[];
};
const control = envelopes.difference.find(({ fixture, kind }) => fixture === inputs.entry_path && kind === "read");
let qualified = null;
if (control) {
  const reads = (await observePaths(bytes, Boolean(inputs.needs_sha256lib), mode))
    .filter(({ kind }) => kind === "read");
  assert.equal(reads.length, 1);
  const [read] = reads;
  assert.equal(read.owner, control.owner);
  assert.equal(read.components.map(({ spelling }) => spelling).join("::"), control.qualified);
  assert.deepEqual(read.expression, control[mode]);
  [qualified] = projectPaths(reads);
}
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify({ bare, qualified }) }, readings: [] }));
