import assert from "node:assert/strict";
import { join } from "node:path";
import { withWorkspaceFixture } from "../../../workspace-fixture";
import { nativeSnapshotSource } from "../../native-source-fixture";

type Range = [number, number];
type Component = { spelling: string; range: Range; path?: number[] };
type Occurrence = {
  kind: "read" | "call" | "runtime" | "raise" | "emit" | "record";
  components: Component[];
  expression: Range;
  path?: number[];
};
type Owner = string | Record<string, string | number | null>;
type Callable = { owner: Owner; leaves: Occurrence[] };
type Mode = "native" | "krs";

export async function observePaths(bytes: Buffer, needsSha256lib: boolean, mode: Mode) {
  let callables: Callable[];
  if (mode === "native") {
    const oracle = Bun.env.STARSTREAM_NATIVE_EXPRESSION_LOCATIONS;
    assert.ok(oracle, "Set STARSTREAM_NATIVE_EXPRESSION_LOCATIONS to the frozen native observer");
    const fixture = await nativeSnapshotSource({ $hex: bytes.toString("hex") }, needsSha256lib,
      "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
    callables = await withWorkspaceFixture(fixture, (_root, entry) => {
      const result = Bun.spawnSync([oracle, "--qualified-expression-paths", entry]);
      assert.equal(result.exitCode, 0, result.stderr.toString());
      return (JSON.parse(result.stdout.toString()) as { declarations: Callable[] }).declarations;
    });
  } else {
    const bridge = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
    const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
    assert.ok(bridge && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR");
    const result = Bun.spawnSync([bridge, ir, "input.star", "--qualified-expression-paths"], { stdin: bytes });
    assert.equal(result.exitCode, 0, result.stderr.toString());
    callables = JSON.parse(result.stdout.toString()) as Callable[];
  }
  const decoder = new TextDecoder("utf-8", { fatal: true });
  const observations = callables.flatMap(({ owner, leaves }) => {
    const canonicalOwner = typeof owner === "string" ? owner : Object.fromEntries(
      Object.entries(owner).sort(([left], [right]) => left.localeCompare(right)));
    return leaves.map(({ kind, components, expression, path }) => {
      assert.ok(components.length >= 2, "A qualified expression has at least two identifiers");
      const componentPaths = new Set<string>();
      const [expressionStart, expressionEnd] = expression;
      assert.ok(Number.isSafeInteger(expressionStart) && Number.isSafeInteger(expressionEnd));
      let previousEnd = expressionStart;
      for (const component of components) {
        const [start, end] = component.range;
        assert.ok(Number.isSafeInteger(start) && Number.isSafeInteger(end));
        assert.ok(start >= previousEnd && start < end && end <= expressionEnd && end <= bytes.length);
        assert.equal(decoder.decode(bytes.subarray(start, end)), component.spelling);
        if (mode === "krs") {
          assert.ok(path && path.every(index => Number.isSafeInteger(index) && index >= 0));
          assert.ok(component.path && component.path.length > path.length &&
            component.path.every((index, position) => Number.isSafeInteger(index) && index >= 0 &&
              (position >= path.length || index === path[position])));
          const key = component.path.join(".");
          assert.ok(!componentPaths.has(key), "Repeated identifier provenance path");
          componentPaths.add(key);
        }
        previousEnd = end;
      }
      return { owner: canonicalOwner, kind, components, expression, path };
    });
  }).sort((left, right) => left.components[0].range[0] - right.components[0].range[0]);
  for (let index = 1; index < observations.length; index++) {
    assert.notEqual(observations[index - 1].components[0].range[0], observations[index].components[0].range[0],
      "Repeated qualified expression occurrence");
  }
  return observations;
}

export function projectPaths(observations: Awaited<ReturnType<typeof observePaths>>) {
  return observations.map(({ owner, kind, components }) => ({
    owner, kind, components: components.map(({ spelling, range }) => ({ spelling, range })),
  }));
}

if (import.meta.main) {
  const { protocol, inputs } = await Bun.stdin.json() as {
    protocol: string; inputs: { source: { $hex: string }; entry_path: string; needs_sha256lib?: boolean };
  };
  const pins = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "SOURCES.toml")).text()) as {
    case: { id: string; sha256: string; needs_sha256lib?: boolean }[];
  };
  assert.equal(protocol, "kink-implementation/6");
  const pin = pins.case.find(({ id }) => id === inputs.entry_path);
  const bytes = Buffer.from(inputs.source.$hex, "hex");
  assert.ok(pin, "Expected a source from the native Wasm snapshot corpus");
  assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), pin.sha256);
  assert.equal(Boolean(inputs.needs_sha256lib), Boolean(pin.needs_sha256lib));
  const mode = Bun.argv[2];
  assert.ok(mode === "native" || mode === "krs");
  const projected = projectPaths(await observePaths(bytes, Boolean(pin.needs_sha256lib), mode));
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(projected) }, readings: [] }));
}
