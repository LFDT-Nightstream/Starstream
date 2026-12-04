import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import { parseExactJson } from "../../../../krs-run";

type Identifier = { sort: string; text: string };
type Fixture = { id: string; sourceSha256: string; identifiers: Identifier[] };
type Receipt = { nativePin: string; oracleSha256: string; cases: Fixture[] };
type ParseResult = { admitted: false } | { admitted: true; ast?: unknown };
type Term =
  | { node: "KApply"; args: Term[] }
  | { node: "KToken"; sort: { name: string }; token: string };
type Parser = {
  initSync: (wasm: ArrayBuffer) => void;
  parseProgramWithProvenance: (options: {
    definition: string; moduleName: string; sort: string; program: string;
    includePrelude: boolean; programSourceName: string;
  }) => {
    status: "parsed";
    kast: { term: Term };
    provenance: { byteLength: number; occurrences: { path: number[]; startByte: number; endByte: number }[] };
  } | { status: "parse-error"; error: unknown };
};

const receipt = await Bun.file(join(import.meta.dir, "NATIVE-RECEIPTS.json")).json() as Receipt;
const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string } };
};
assert.equal(request.protocol, "kink-implementation/6");
assert.equal(receipt.nativePin, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");
const bytes = Buffer.from(request.inputs.source.$hex, "hex");
const expected = receipt.cases.find(entry => `${entry.id}.star` === request.inputs.entry_path);
assert.ok(expected, "Unrecorded Unicode identifier fixture");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), expected.sourceSha256);
const text = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true }).decode(bytes);

async function observeNative(): Promise<ParseResult> {
  const oracle = Bun.env.STARSTREAM_NATIVE_AST_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_NATIVE_AST_ORACLE to the frozen native AST observer");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.oracleSha256);
  const response = Bun.spawnSync([oracle, "--parse"], {
    stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs: { ast: { $text: text } } })),
  });
  assert.equal(response.exitCode, 0, response.stderr.toString());
  const result = parseExactJson(response.stdout.toString()) as { end: string; cells?: { ast: unknown } };
  if (result.end === "rejected") return { admitted: false };
  assert.equal(result.end, "final");
  assert.ok(result.cells?.ast !== undefined);
  return { admitted: true, ast: result.cells.ast };
}

function observeCli(): ParseResult {
  const krs = Bun.env.KRS ?? "krs";
  const model = Bun.env.STARSTREAM_SOURCE_MODEL ?? resolve(import.meta.dir, "../../../..");
  const response = Bun.spawnSync([
    krs, "run", "--package", "starstream-syntax", "--definition", "parse", "--output", "end", "--color", "never", "-",
  ], { cwd: model, stdin: bytes });
  if (response.exitCode !== 0) {
    const error = response.stderr.toString();
    const codes = [...error.matchAll(/^error\[([^\]]+)\]:/gm)].map(([, code]) => code);
    assert.deepEqual(codes, ["krs::exec::parse"], error);
    return { admitted: false };
  }
  const result = parseExactJson(response.stdout.toString()) as { class: string; cells: { ast: unknown } };
  assert.equal(result.class, "finished", response.stdout.toString());
  assert.ok(result.cells.ast !== undefined);
  return { admitted: true, ast: result.cells.ast };
}

async function observeWasm(fixture: Fixture): Promise<ParseResult> {
  const { STARSTREAM_KRS_PROVENANCE_BINDINGS: bindings, STARSTREAM_KRS_PROVENANCE_WASM: wasm,
    STARSTREAM_KRS_PARSE_DEFINITION: definition } = Bun.env;
  assert.ok(bindings && wasm && definition, "Set the typed Wasm bindings, engine and emitted parse definition");
  const parser = await import(bindings) as Parser;
  parser.initSync(await Bun.file(wasm).arrayBuffer());
  const parsed = parser.parseProgramWithProvenance({
    definition: await Bun.file(definition).text(),
    sort: "SourceFile", moduleName: "STARSTREAM-SYNTAX-TERMS-SYNTAX",
    program: text, programSourceName: request.inputs.entry_path, includePrelude: true,
  });
  if (parsed.status === "parse-error") return { admitted: false };
  assert.equal(parsed.provenance.byteLength, bytes.length);
  const ranges = new Map(parsed.provenance.occurrences.map(site => [site.path.join("."), site]));
  const names: string[] = [];
  function visit(term: Term, path: number[]) {
    if (term.node === "KApply") {
      term.args.forEach((child, i) => visit(child, [...path, i]));
      return;
    }
    const sort = term.sort.name;
    if (sort !== "Id" && sort !== "TestKeyword") return;
    const range = ranges.get(path.join("."));
    assert.ok(range);
    assert.ok(range.startByte >= 0 && range.startByte < range.endByte && range.endByte <= bytes.length);
    assert.equal(bytes.subarray(range.startByte, range.endByte).toString("utf8"), term.token);
    names.push(JSON.stringify({ sort, text: term.token }));
  }
  visit(parsed.kast.term, []);
  assert.deepEqual(names.sort(), fixture.identifiers.map(name => JSON.stringify(name)).sort());
  return { admitted: true };
}

function encodeAst(ast: unknown): string {
  const canonical = JSON.stringify(ast, (_key, value) => {
    if (value === null || typeof value !== "object" || Array.isArray(value) || JSON.isRawJSON(value)) return value;
    // The native observer tags TestKeyword. The CLI AST serializes its spelling directly.
    if (Object.keys(value).length === 1 && value.$token?.sort === "TestKeyword") {
      assert.equal(value.$token.text, "test");
      return value.$token.text;
    }
    return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
  });
  return Buffer.from(canonical, "utf8").toString("hex");
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--cli" || mode === "--wasm");
const result = mode === "--native" ? await observeNative() : mode === "--cli" ? observeCli() : await observeWasm(expected);
if (result.admitted) {
  const cells = result.ast === undefined ? {} : { diagnostic: encodeAst(result.ast) };
  console.log(JSON.stringify({ end: "final", cells, readings: [] }));
} else {
  console.log(JSON.stringify({ end: "rejected", readings: [] }));
}
