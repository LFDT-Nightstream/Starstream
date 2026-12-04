import assert from "node:assert/strict";

type Range = [number, number];
type Identifier = { spelling: string; range: Range };
type Kind = "struct" | "enum" | "utxo" | "token";
type Variant = { name: Identifier; fields: Identifier[] };
export type Declaration = { kind: Kind; name: Identifier; fields: Identifier[]; variants: Variant[] };

type DebugNode = { label: string; indent: number; children: DebugNode[] };

function debugTree(section: string): DebugNode {
  const root: DebugNode = { label: "AST", indent: -1, children: [] };
  const parents = [root];
  for (const line of section.split("\n")) {
    const label = line.trim();
    if (!label || /^[)\]}]+,?$/.test(label)) continue;
    const indent = line.length - line.trimStart().length;
    while (parents.at(-1)!.indent >= indent) parents.pop();
    const node = { label, indent, children: [] };
    parents.at(-1)!.children.push(node);
    if (/[([{]$/.test(label)) parents.push(node);
  }
  return root;
}

function* debugNodes(node: DebugNode): Generator<DebugNode> {
  yield node;
  for (const child of node.children) yield* debugNodes(child);
}

function identifier(source: Buffer, range: Range): Identifier {
  const [start, end] = range;
  assert.ok(0 <= start && start < end && end <= source.length);
  const spelling = new TextDecoder("utf-8", { fatal: true }).decode(source.subarray(start, end));
  return { spelling, range };
}

const definitionKinds = new Map<string, Kind>([
  ["StructDef {", "struct"],
  ["EnumDef {", "enum"],
  ["UtxoDef {", "utxo"],
  ["TokenDef {", "token"],
]);

export function nativeDeclarationOrigins(section: string, source: Buffer): Declaration[] {
  function nameOf(node: DebugNode): Identifier {
    const name = node.children.find(child => child.label === "name: Identifier {");
    const spelling = name?.children.find(child => child.label.startsWith("name: "));
    const span = name?.children.find(child => child.label.startsWith("span: "))?.label.match(/^span: (\d+)\.\.(\d+),$/);
    assert.ok(spelling && span, node.label);
    const id = identifier(source, [Number(span[1]), Number(span[2])]);
    assert.equal(JSON.parse(spelling.label.slice(6, -1)), id.spelling);
    return id;
  }

  const declarations: Declaration[] = [];
  for (const node of debugNodes(debugTree(section))) {
    const kind = definitionKinds.get(node.label);
    if (!kind) continue;
    const children = [...debugNodes(node)];
    const fields = kind === "enum" ? [] : children
      .filter(child => ["StructField {", "UtxoGlobal {", "TokenGlobal {"].includes(child.label))
      .map(nameOf);
    const variants = children.filter(child => child.label === "EnumVariant {").map(variant => ({
      name: nameOf(variant),
      fields: Array.from(debugNodes(variant)).filter(child => child.label === "StructField {").map(nameOf),
    }));
    declarations.push({ kind, name: nameOf(node), fields, variants });
  }
  return declarations;
}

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
type Occurrence = { term: Term; path: number[] };

export async function typedDeclarationObserver() {
  const { STARSTREAM_KRS_PROVENANCE_BINDINGS: bindings, STARSTREAM_KRS_PROVENANCE_WASM: wasm,
    STARSTREAM_KRS_PARSE_IR: ir, STARSTREAM_KRS_PARSE_DEFINITION: definition } = Bun.env;
  assert.ok(bindings && wasm && ir && definition, "Set the typed parser bindings, Wasm, Definition IR, and K definition");
  const parser: Parser = await import(bindings);
  parser.initSync(await Bun.file(wasm).arrayBuffer());
  const grammar = await Bun.file(definition).text();
  const { modules } = await Bun.file(ir).json() as ParserIr;
  const productions = new Map<string, { family: string; variant: string; fields: (string | undefined)[] }>();
  for (const { sentences } of modules) {
    for (const { sentence_kind, sentence } of sentences) {
      if (sentence_kind !== "production") continue;
      const [family, variant] = sentence.symbol.declaration?.segments.slice(-2) ?? [];
      if (family && variant) productions.set(sentence.symbol.emitted_name, { family, variant,
        fields: sentence.items.filter(({ item_kind }) => item_kind === "non_terminal").map(({ field }) => field) });
    }
  }

  const productionOf = ({ term }: Occurrence) => term.node === "KApply" ? productions.get(term.label.name) : undefined;

  function* terms({ term, path }: Occurrence): Generator<Occurrence> {
    yield { term, path };
    if (term.node === "KApply") {
      for (const [index, child] of term.args.entries()) yield* terms({ term: child, path: [...path, index] });
    }
  }

  return function typedDeclarationOrigins(source: Buffer, sourceName: string): Declaration[] {
    const parsed = parser.parseProgramWithProvenance({
      definition: grammar, program: new TextDecoder("utf-8", { fatal: true }).decode(source),
      programSourceName: sourceName, moduleName: "STARSTREAM-SYNTAX-TERMS-SYNTAX",
      sort: "SourceFile", includePrelude: true,
    });
    assert.ok(parsed.status === "parsed", JSON.stringify(parsed));
    assert.equal(parsed.provenance.sourceName, sourceName);
    assert.equal(parsed.provenance.byteLength, source.length);
    const ranges = new Map(parsed.provenance.occurrences.map(({ path, startByte, endByte }) =>
      [path.join("."), [startByte, endByte] as Range]));
    assert.equal(ranges.size, parsed.provenance.occurrences.length);

    function nameOf(node: Occurrence): Identifier {
      const index = productionOf(node)?.fields.indexOf("name") ?? -1;
      const path = [...node.path, index].join(".");
      const range = ranges.get(path);
      assert.ok(index >= 0 && range, `Expected a written name at ${sourceName}:${path}`);
      return identifier(source, range);
    }

    const isAggregateField = (child: Occurrence) => productionOf(child)?.family === "FieldSyntax";
    const isUtxoField = (child: Occurrence) => productionOf(child)?.family === "StorageFields";
    const isTokenField = (child: Occurrence) => {
      const shape = productionOf(child);
      return shape?.family === "Field" && ["TokenField", "IndexedTokenField"].includes(shape.variant);
    };
    const declarations: Declaration[] = [];
    for (const node of terms({ term: parsed.kast.term, path: [] })) {
      const production = productionOf(node);
      let kind: Kind;
      if (production?.family === "Aggregate") {
        assert.ok(["Struct", "EmptyStruct", "Enum", "EmptyEnum"].includes(production.variant));
        kind = production.variant.endsWith("Struct") ? "struct" : "enum";
      } else if (production?.family === "Utxo") {
        kind = "utxo";
      } else if (production?.family === "Token") {
        kind = "token";
      } else {
        continue;
      }
      const children = Array.from(terms(node));
      const filter = kind === "struct" ? isAggregateField : kind === "utxo" ? isUtxoField : isTokenField;
      const fields = kind === "enum" ? [] : children.filter(filter).map(nameOf);
      const variants = children.filter(child => productionOf(child)?.family === "VariantSyntax").map(variant => ({
        name: nameOf(variant),
        fields: Array.from(terms(variant)).filter(isAggregateField).map(nameOf),
      }));
      declarations.push({ kind, name: nameOf(node), fields, variants });
    }
    return declarations;
  };
}
