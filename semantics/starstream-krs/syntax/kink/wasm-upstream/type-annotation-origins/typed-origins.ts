import assert from "node:assert/strict";
import { inSourceOrder, type Owner, type Range, type Spelling, type TypeOrigins } from "./origins";

type Term =
  | { node: "KApply"; label: { name: string }; args: Term[] }
  | { node: "KToken"; token: string };
type Parser = {
  initSync: (wasm: ArrayBuffer) => void;
  parseProgramWithProvenance: (options: {
    definition: string; moduleName: string; sort: string; program: string;
    includePrelude: boolean; programSourceName: string;
  }) => {
    status: "parsed"; kast: { term: Term };
    provenance: { sourceName: string; byteLength: number; occurrences: { path: number[]; startByte: number; endByte: number }[] };
  } | { status: "parse-error"; error: unknown };
};
type Production = { symbol: { emitted_name: string; declaration?: { segments: string[] } };
  items: { item_kind: string; field?: string }[] };
type ParserIr = { modules: { sentences: { sentence_kind: string; sentence: Production }[] }[] };
type Fields = { family: string; variant: string; slots: (string | undefined)[] };

export async function typedOrigins(bytes: Buffer, sourceName: string): Promise<TypeOrigins> {
  const { STARSTREAM_KRS_PROVENANCE_BINDINGS: bindings, STARSTREAM_KRS_PROVENANCE_WASM: wasm,
    STARSTREAM_KRS_PARSE_IR: ir, STARSTREAM_KRS_PARSE_DEFINITION: definition } = Bun.env;
  assert.ok(bindings && wasm && ir && definition, "Set the typed Wasm binding, parser Definition IR, and corresponding K definition");
  const parser: Parser = await import(bindings);
  parser.initSync(await Bun.file(wasm).arrayBuffer());
  const { modules } = await Bun.file(ir).json() as ParserIr;
  const fields = new Map<string, Fields>();
  for (const { sentences } of modules) {
    for (const { sentence_kind, sentence } of sentences) {
      if (sentence_kind !== "production") continue;
      const [family, variant] = sentence.symbol.declaration?.segments.slice(-2) ?? [];
      if (!family || !variant) continue;
      fields.set(sentence.symbol.emitted_name, { family, variant,
        slots: sentence.items.filter(({item_kind}) => item_kind === "non_terminal").map(({field}) => field) });
    }
  }

  const parsed = parser.parseProgramWithProvenance({
    definition: await Bun.file(definition).text(),
    program: new TextDecoder("utf-8", { fatal: true }).decode(bytes),
    moduleName: "STARSTREAM-SYNTAX-TERMS-SYNTAX", sort: "SourceFile", includePrelude: true,
    programSourceName: sourceName,
  });
  assert.ok(parsed.status === "parsed", JSON.stringify(parsed));
  assert.equal(parsed.provenance.sourceName, sourceName);
  assert.equal(parsed.provenance.byteLength, bytes.length);
  const ranges = new Map(parsed.provenance.occurrences.map(({ path, startByte, endByte }) =>
    [path.join("."), [startByte, endByte] as Range]));
  assert.equal(ranges.size, parsed.provenance.occurrences.length);
  const identifiers: TypeOrigins["identifiers"] = [];
  const tuples: TypeOrigins["tuples"] = [];

  function location(path: number[]): Spelling {
    const range = ranges.get(path.join("."));
    assert.ok(range && range[0] >= 0 && range[0] < range[1] && range[1] <= bytes.length,
      `Missing typed source range for ${sourceName} occurrence ${path.join(".")}`);
    return { range, spelling: bytes.subarray(...range).toString() };
  }

  function nameComponents(term: Term, path: number[], owner: Owner) {
    if (term.node === "KToken") {
      identifiers.push({ owner, ...location(path) });
      return;
    }
    const production = fields.get(term.label.name);
    assert.ok(production?.family === "Scope", term.label.name);
    term.args.forEach((child, index) => nameComponents(child, [...path, index], owner));
  }

  function visit(term: Term, path: number[], owner?: Owner, signature = "callable", variantRecord = false) {
    if (term.node !== "KApply") return;
    const production = fields.get(term.label.name);
    const { family, variant, slots } = production ?? { family: "", variant: "", slots: [] };
    const signatureKind = family === "Signature" ? variant.includes("Effect") ? "effect"
      : variant.includes("Event") ? "event" : "ABI method" : signature;
    const insideVariant = variantRecord || family === "VariantSyntax" && variant === "StructVariant";

    if (owner) {
      if (family === "Integer" || family === "Type" || family === "Unit") {
        assert.equal(term.args.length, 0, term.label.name);
        identifiers.push({ owner, ...location(path) });
      } else if (family === "Annotation" && variant === "Tuple") {
        tuples.push({ owner, ...location(path) });
      } else if (family === "Annotation" || family === "OpenGenericItems" && variant === "Tail") {
        const index = slots.indexOf("name");
        assert.ok(index >= 0, term.label.name);
        nameComponents(term.args[index]!, [...path, index], owner);
      }
    }

    function ownsAnnotation(field: string | undefined) {
      if (field === "ty") {
        if (family === "FormalParameters" || family === "UtxoFormalParameters") return `${signatureKind} formal`;
        if (family === "StorageFields") return "UTXO storage field";
        if (family === "Field") return "token storage field";
        if (family === "FieldSyntax") return insideVariant ? "variant record field" : "record field";
        if (family === "Block" && slots.includes("name")) return "local annotation";
        if (family === "Declaration" || family === "Member") return "callable result";
      }
      if (field === "result" && (family === "Signature" || family === "Implementation")) return `${signatureKind} result`;
      if (field === "types" && family === "VariantSyntax" && variant === "TupleVariant") return "variant tuple field";
      return undefined;
    }

    term.args.forEach((child, index) => {
      const kind = ownsAnnotation(slots[index]);
      if (!kind) {
        visit(child, [...path, index], owner, signatureKind, insideVariant);
      } else {
        const name = slots.indexOf("name");
        assert.ok(name >= 0, term.label.name);
        visit(child, [...path, index], { kind, ...location([...path, name]) }, signatureKind, insideVariant);
      }
    });
  }
  visit(parsed.kast.term, []);
  return { identifiers: inSourceOrder(identifiers), tuples: inSourceOrder(tuples) };
}
