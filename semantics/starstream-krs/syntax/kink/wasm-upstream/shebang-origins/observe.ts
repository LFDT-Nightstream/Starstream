import assert from "node:assert/strict";
import { basename, join, resolve } from "node:path";

type Range = [number, number];
type Shebang = { range: Range; text: string };
type Case = { id: string; source_sha256: string; snapshot_sha256: string };
type Term =
  | { node: "KApply"; label: { name: string }; args: Term[] }
  | { node: "KToken"; sort: { name: string }; token: string };
type Parser = {
  initSync: (binary: ArrayBuffer) => void;
  parseProgramWithProvenance: (options: {
    definition: string; moduleName: string; sort: string; program: string;
    includePrelude: boolean; programSourceName: string;
  }) => {
    status: "parsed"; kast: { term: Term };
    provenance: { sourceName: string; byteLength: number; occurrences: { path: number[]; startByte: number; endByte: number }[] };
  } | { status: "parse-error"; error: unknown };
};
type Production = {
  symbol: { emitted_name: string; declaration?: { crate_name: string; segments: string[] } };
  items: { item_kind: string; field?: string }[];
};

const repository = Bun.env.STARSTREAM_NATIVE_REPOSITORY ?? resolve(import.meta.dir, "../../../../../..");
const provenance = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "PROVENANCE.toml")).text()) as {
  starstream: string; wrapper_sha256: string; wrapper_log_sha256: string; case: Case[];
};
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: { entry_path: string; source: { $hex: string } };
};
assert.equal(protocol, "kink-implementation/6");
const selected = provenance.case.find(row => row.id === inputs.entry_path);
assert.ok(selected, "Expected an original shebang comparison fixture");
const sourceCase = selected;
const sha256 = (bytes: Uint8Array) => Bun.CryptoHasher.hash("sha256", bytes, "hex");
function pinnedFile(path: string) {
  const result = Bun.spawnSync(["git", "-C", repository, "show", `${provenance.starstream}:${path}`]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}

const source = Buffer.from(inputs.source.$hex, "hex");
assert.equal(sha256(source), sourceCase.source_sha256);
assert.deepEqual(source, pinnedFile(`starstream-to-wasm/tests/${sourceCase.id}`));
const decoder = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });
function slice(range: Range): Shebang {
  const [start, end] = range;
  assert.ok(Number.isSafeInteger(start) && Number.isSafeInteger(end) && start >= 0 && start < end && end <= source.byteLength);
  return { range, text: decoder.decode(source.subarray(start, end)) };
}

async function nativeShebang(): Promise<Shebang | null> {
  const baseline = Bun.TOML.parse(await Bun.file(join(repository, "semantics/starstream-krs/docs/native-baseline.toml")).text()) as {
    completion_target_snapshot_wrappers: {
      starstream: string; suite: string; wrapper_sha256: string; log_sha256: string;
      environment: { INSTA_UPDATE: string }; passed: string[];
    };
  };
  const receipt = baseline.completion_target_snapshot_wrappers;
  assert.equal(receipt.starstream, provenance.starstream);
  assert.equal(receipt.suite, "starstream-to-wasm/snapshots");
  assert.equal(receipt.wrapper_sha256, provenance.wrapper_sha256);
  assert.equal(receipt.wrapper_sha256, sha256(pinnedFile("starstream-to-wasm/tests/snapshots.rs")));
  assert.equal(receipt.log_sha256, provenance.wrapper_log_sha256);
  assert.equal(receipt.environment.INSTA_UPDATE, "no");
  assert.ok(receipt.passed.includes("inputs"));

  const snapshot = pinnedFile(`starstream-to-wasm/tests/snapshots/inputs@${basename(sourceCase.id)}.snap`);
  assert.equal(sha256(snapshot), sourceCase.snapshot_sha256);
  const section = snapshot.toString().split("==== AST ====\n");
  assert.equal(section.length, 2);
  const observed = /^Program \{\n    shebang: (?:None,|Some\(\n        Comment\(\n            (\d+)\.\.(\d+),\n        \),\n    \),)\n    definitions: \[/.exec(section[1]);
  assert.ok(observed, "Expected the native Program shebang field");
  return observed[1] === undefined ? null : slice([Number(observed[1]), Number(observed[2])]);
}

async function typedShebang(): Promise<Shebang | null> {
  const { STARSTREAM_KRS_PROVENANCE_BINDINGS: bindings, STARSTREAM_KRS_PROVENANCE_WASM: wasm,
    STARSTREAM_KRS_PARSE_IR: ir, STARSTREAM_KRS_PARSE_DEFINITION: definition } = Bun.env;
  assert.ok(bindings && wasm && ir && definition, "Set the typed Wasm bindings and matching parser artifacts");
  const parser: Parser = await import(bindings);
  parser.initSync(await Bun.file(wasm).arrayBuffer());
  const parsed = parser.parseProgramWithProvenance({
    definition: await Bun.file(definition).text(), moduleName: "STARSTREAM-SYNTAX-TERMS-SYNTAX",
    sort: "SourceFile", program: decoder.decode(source), includePrelude: true, programSourceName: sourceCase.id,
  });
  assert.ok(parsed.status === "parsed", JSON.stringify(parsed));
  assert.equal(parsed.provenance.byteLength, source.byteLength);
  assert.equal(parsed.provenance.sourceName, sourceCase.id);
  const { modules } = await Bun.file(ir).json() as {
    modules: { sentences: { sentence_kind: string; sentence: Production }[] }[];
  };
  const named = modules.flatMap(module => module.sentences).filter(({ sentence_kind, sentence }) =>
    sentence_kind === "production" && sentence.symbol.declaration?.crate_name === "starstream_syntax"
      && ["parse::File::WithShebang", "parse::ParsedDeclarations::Cons", "parse::ParsedDeclarations::Nil"]
        .includes(sentence.symbol.declaration.segments.join("::")));
  const term = parsed.kast.term;
  assert.ok(term.node === "KApply");
  const constructor = named.find(({ sentence }) => sentence.symbol.emitted_name === term.label.name);
  assert.ok(constructor, "Expected the selected raw SourceFile constructor");
  const fields = constructor.sentence.items.filter(item => item.item_kind === "non_terminal");
  const index = fields.findIndex(item => item.field === "shebang");
  if (index < 0) {
    assert.equal(constructor.sentence.symbol.declaration?.segments.at(1), "ParsedDeclarations");
    return null;
  }
  assert.equal(constructor.sentence.symbol.declaration?.segments.at(1), "File");
  const token = term.args[index];
  assert.ok(token.node === "KToken");
  assert.equal(token.sort.name, "Shebang");
  const locations = parsed.provenance.occurrences.filter(occurrence => occurrence.path.length === 1 && occurrence.path[0] === index);
  assert.equal(locations.length, 1);
  const observed = slice([locations[0].startByte, locations[0].endByte]);
  assert.equal(observed.text, token.token);
  return observed;
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const shebang = mode === "--native" ? await nativeShebang() : await typedShebang();
const observation = { source_sha256: sourceCase.source_sha256, shebang };
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
