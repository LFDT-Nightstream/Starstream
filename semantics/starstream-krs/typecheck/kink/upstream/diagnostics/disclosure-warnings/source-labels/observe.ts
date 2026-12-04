import assert from "node:assert/strict";
import { locatedSourceParser } from "../../../../../../syntax/provenance/parse";
import { withWorkspaceFixture } from "../../../../../../syntax/kink/workspace-fixture";
import { checkerReports, type Inputs, type Report } from "../observe";

const { protocol, inputs: given } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Inputs;
};
assert.equal(protocol, "kink-implementation/6");
const inputs = {
  ...given,
  entry_path: given.entry_path ?? "main.star",
  workspace: given.workspace ?? false,
  fixture_paths: given.fixture_paths ?? [],
  fixture_sources: given.fixture_sources ?? [],
};
const sources = new Map([
  [inputs.entry_path, inputs.source],
  ...inputs.fixture_paths.map((path, index) => [path, inputs.fixture_sources[index]] as const),
]);

async function observe(): Promise<Report[]> {
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_NATIVE_DISCLOSURE_LABELS;
    assert.ok(oracle, "Set STARSTREAM_NATIVE_DISCLOSURE_LABELS to the pinned native checker");
    return withWorkspaceFixture(inputs, (root, entry) => {
      const response = Bun.spawnSync([oracle, root, entry]);
      assert.equal(response.exitCode, 0, response.stderr.toString());
      return JSON.parse(response.stdout.toString());
    });
  }
  const parser = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  assert.ok(parser && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR");
  return checkerReports(inputs, undefined, locatedSourceParser(parser, ir));
}

const reports = (await observe()).map(({ facet, phase, diagnostics }) => ({
  facet, phase, diagnostics: diagnostics.map(({ kind, module, code, primary }) => {
    if (kind === "error") return { kind, module, code };
    assert.ok(primary, "Expected a source range for W0001");
    assert.equal(primary.module, module);
    const source = sources.get(module);
    assert.ok(source, module);
    const bytes = Buffer.from(source.$hex, "hex");
    const { start, end } = primary;
    assert.ok(Number.isSafeInteger(start) && Number.isSafeInteger(end) && start >= 0 && start < end && end <= bytes.length);
    const text = new TextDecoder("utf-8", { fatal: true }).decode(bytes.subarray(start, end));
    return { kind, module, code, primary: { start, end, text } };
  }),
}));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(reports) }, readings: [] }));
