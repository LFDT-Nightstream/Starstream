import assert from "node:assert/strict";
import { locatedSourceParser } from "../../../provenance/parse";
import { withWorkspaceFixture } from "../../workspace-fixture";
import { nativeSnapshotSource } from "../native-source-fixture";

type ByteRange = [number, number];
type Declaration = {
  kind: "Helper" | "Coordinator" | "Abi";
  name: string;
  declaration: ByteRange;
  identifier: ByteRange;
  parameterNames: ByteRange[];
  methods?: { name: string; identifier: ByteRange }[];
};

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; needs_sha256lib?: boolean };
};
assert.equal(request.protocol, "kink-implementation/6");
const { source, needs_sha256lib } = request.inputs;
const native = Bun.argv.includes("--native") ? Bun.env.STARSTREAM_NATIVE_AST_SPANS : undefined;
if (Bun.argv.includes("--native")) assert.ok(native, "Set STARSTREAM_NATIVE_AST_SPANS to the pinned AST observer");

const fixture = await nativeSnapshotSource(source, Boolean(native && needs_sha256lib));
const declarations = await withWorkspaceFixture(fixture, (_root, entry): Declaration[] => {
  if (native) {
    const result = Bun.spawnSync([native, entry]);
    assert.equal(result.exitCode, 0, result.stderr.toString());

    return JSON.parse(result.stdout.toString());
  }

  const bridge = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  assert.ok(bridge && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR");
  const observations: Declaration[] = [];
  const parse = locatedSourceParser(bridge, ir, (_module, origins) => {
    for (const { kind, name, declaration, start, end, parameterNames, methods } of origins) {
      assert.ok(parameterNames, `Missing formal occurrences for ${name}`);
      observations.push({
        kind, name, declaration, identifier: [start, end], parameterNames,
        methods: methods?.map(({ name, start, end }) => ({ name, identifier: [start, end] })),
      });
    }
  });
  parse(entry, fixture.entry_path);
  return observations;
});

const bytes = Buffer.from(source.$hex, "hex");
function text([start, end]: ByteRange) {
  assert.ok(Number.isSafeInteger(start) && Number.isSafeInteger(end));
  assert.ok(start >= 0 && start < end && end <= bytes.length);
  return new TextDecoder("utf-8", { fatal: true }).decode(bytes.subarray(start, end));
}

assert.ok(declarations.length, "Expected a callable or ABI declaration");
const projected = declarations.map(({ kind, name, declaration: [start], identifier, parameterNames, methods }) => {
  assert.equal(text(identifier), name);
  return {
    kind, name, start, identifier,
    parameters: parameterNames.map(identifier => ({ name: text(identifier), identifier })),
    methods: methods?.map(({ name, identifier }) => {
      assert.equal(text(identifier), name);
      return { name, identifier };
    }),
  };
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(projected) }, readings: [] }));
