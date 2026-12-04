import assert from "node:assert/strict";
import { sourceOrder, type Form, type Identifier, type PatternOrigin, type Range, type Role } from "./origins";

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
type Production = {
  symbol: { emitted_name: string; declaration?: { segments: string[] } };
  items: { item_kind: string; field?: string }[];
};
type ParserIr = { modules: { sentences: { sentence_kind: string; sentence: Production }[] }[] };
type Fields = { family: string; variant: string; slots: (string | undefined)[] };

export async function typedPatternObserver() {
  const { STARSTREAM_KRS_PROVENANCE_BINDINGS: bindings, STARSTREAM_KRS_PROVENANCE_WASM: wasm,
    STARSTREAM_KRS_PARSE_IR: ir, STARSTREAM_KRS_PARSE_DEFINITION: definition } = Bun.env;
  assert.ok(bindings && wasm && ir && definition, "Set the typed parser bindings, Wasm, Definition IR, and K definition");
  const parser: Parser = await import(bindings);
  parser.initSync(await Bun.file(wasm).arrayBuffer());
  const grammar = await Bun.file(definition).text();
  const { modules } = await Bun.file(ir).json() as ParserIr;
  const forms = new Map<string, Fields>();
  for (const { sentences } of modules) {
    for (const { sentence_kind, sentence } of sentences) {
      if (sentence_kind !== "production") continue;
      const [family, variant] = sentence.symbol.declaration?.segments.slice(-2) ?? [];
      if (family && variant) forms.set(sentence.symbol.emitted_name, { family, variant,
        slots: sentence.items.filter(({ item_kind }) => item_kind === "non_terminal").map(({ field }) => field) });
    }
  }

  return function typedPatternOrigins(bytes: Buffer, sourceName: string): PatternOrigin[] {
    const decoder = new TextDecoder("utf-8", { fatal: true });
    const parsed = parser.parseProgramWithProvenance({
      definition: grammar, program: decoder.decode(bytes), programSourceName: sourceName,
      moduleName: "STARSTREAM-SYNTAX-TERMS-SYNTAX", sort: "SourceFile", includePrelude: true,
    });
    assert.ok(parsed.status === "parsed", JSON.stringify(parsed));
    assert.equal(parsed.provenance.sourceName, sourceName);
    assert.equal(parsed.provenance.byteLength, bytes.length);
    const ranges = new Map(parsed.provenance.occurrences.map(({ path, startByte, endByte }) =>
      [path.join("."), [startByte, endByte] as Range]));
    assert.equal(ranges.size, parsed.provenance.occurrences.length);
    const output: PatternOrigin[] = [];

    function identifier(path: number[]): Identifier {
      const range = ranges.get(path.join("."));
      assert.ok(range && range[0] >= 0 && range[0] < range[1] && range[1] <= bytes.length,
        `Expected identifier range for ${sourceName} occurrence ${path.join(".")}`);
      return { spelling: decoder.decode(bytes.subarray(...range)), range };
    }

    function nameParts(term: Term, path: number[]): Identifier[] {
      const isQualified = term.node === "KApply" && forms.get(term.label.name)?.family === "Scope";
      return isQualified ? term.args.flatMap((child, index) => nameParts(child, [...path, index])) : [identifier(path)];
    }

    function pattern(term: Term, path: number[], role: Role, owner: Identifier | undefined) {
      if (term.node !== "KApply") return;
      const production = forms.get(term.label.name);
      if (production?.family === "Structure") {
        const index = production.slots.indexOf("name");
        assert.ok(index >= 0 && owner, term.label.name);
        const form: Form = production.variant.endsWith("TuplePattern") ? "tuple-constructor" : "record-constructor";
        const parts = nameParts(term.args[index]!, [...path, index]);
        output.push({ owner, role, form, parts });
        term.args.forEach((child, childIndex) => {
          if (childIndex !== index) pattern(child, [...path, childIndex], role, owner);
        });
      } else if (production?.family === "Scope") {
        assert.ok(owner, term.label.name);
        output.push({ owner, role, form: "qualified-name", parts: nameParts(term, path) });
      } else {
        term.args.forEach((child, index) => pattern(child, [...path, index], role, owner));
      }
    }

    function visit(term: Term, path: number[], owner?: Identifier) {
      if (term.node !== "KApply") return;
      const production = forms.get(term.label.name);
      if (production?.family === "Declaration" || production?.family === "Member") {
        const name = production.slots.indexOf("name");
        if (name >= 0) owner = identifier([...path, name]);
      }
      const role = production?.family === "ArmSyntax" ? "match-arm"
        : production?.family === "Block" ? "let-binding" : undefined;
      term.args.forEach((child, index) => {
        const childPath = [...path, index];
        if (role && production?.slots[index] === "pattern") {
          pattern(child, childPath, role, owner);
        } else {
          visit(child, childPath, owner);
        }
      });
    }

    visit(parsed.kast.term, []);
    return sourceOrder(output);
  };
}
