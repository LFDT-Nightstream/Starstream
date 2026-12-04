import assert from "node:assert/strict";

export type Range = [number, number];
export type Field = { kind: string; spelling: string; range: Range };
type Term =
  | { node: "KApply"; label: { name: string }; args: Term[] }
  | { node: "KToken"; token: string; sort: { name: string } };
type Occurrence = { path: number[]; startByte: number; endByte: number };
type Program = {
  status: "parsed";
  kast: { term: Term };
  provenance: { byteLength: number; sourceName: string; occurrences: Occurrence[] };
} | { status: "parse-error"; error: unknown };
type Parser = {
  initSync: (wasm: ArrayBuffer) => void;
  parseProgramWithProvenance: (options: {
    definition: string; moduleName: string; sort: string; program: string;
    includePrelude: boolean; programSourceName: string;
  }) => Program;
};
type Production = {
  symbol: { emitted_name: string; declaration?: { segments: string[] } };
  items: { item_kind: string; field?: string }[];
};
type ParserIr = { modules: { sentences: { sentence_kind: string; sentence: Production }[] }[] };
type Selection = { kind: string; index: number | null; bareOnly?: boolean };

const n = (kind: string, field: string, bareOnly = false) => ({ kind, field, bareOnly });
const forms: Record<string, Record<string, ReturnType<typeof n>[]>> = {
  Expr: {
    Call: [n("bare-callee", "name")],
    CallNoArguments: [n("bare-callee", "name")],
    RuntimeCall: [n("bare-callee", "name")],
    RuntimeCallWithArguments: [n("bare-callee", "name", true)],
    Raise: [n("bare-callee", "name", true)],
    RaiseNoArguments: [n("bare-callee", "name", true)],
    Emit: [n("bare-callee", "event")],
    EmitNoArguments: [n("bare-callee", "event")],
    MethodCall: [n("method-member", "name")],
    MethodCallNoArguments: [n("method-member", "name")],
    FieldAccess: [n("field-member", "name")],
  },
  ConditionalSyntax: {
    ConditionalIs: [n("if-is-subject", "name"), n("if-is-abi", "abi")],
    ConditionalIsWithoutElse: [n("if-is-subject", "name"), n("if-is-abi", "abi")],
  },
  Otherwise: {
    ElseIfIs: [n("if-is-subject", "name"), n("if-is-abi", "abi")],
    ElseIfIsWithoutElse: [n("if-is-subject", "name"), n("if-is-abi", "abi")],
  },
  Block: {
    AbiYield: [n("yield-abi", "abis")],
    AbiYieldThen: [n("yield-abi", "abis")],
  },
  YieldExpression: {
    YieldWithAbis: [n("yield-abi", "abis")],
  },
  YieldAbiList: {
    More: [n("yield-abi", "abi"), n("yield-abi", "rest")],
    TrailingAbi: [n("yield-abi", "abi")],
  },
};

async function configuration() {
  const bindings = Bun.env.STARSTREAM_KRS_PROVENANCE_BINDINGS;
  const wasm = Bun.env.STARSTREAM_KRS_PROVENANCE_WASM;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  const definition = Bun.env.STARSTREAM_KRS_PARSE_DEFINITION;
  assert.ok(bindings && wasm && ir && definition, "Set the typed KRS Wasm bindings and parser artifacts");
  const parser: Parser = await import(bindings);
  parser.initSync(await Bun.file(wasm).arrayBuffer());
  return {
    parser,
    ir: await Bun.file(ir).json() as ParserIr,
    definition: await Bun.file(definition).text(),
  };
}

export async function observeTypedFields(bytes: Buffer, sourceName: string) {
  const { parser, ir, definition } = await configuration();
  const selectors = new Map<string, Selection[]>();
  let qualified: string | undefined;
  const postfixCallee = new Map<string, number>();
  const abiLists = new Set<string>();
  for (const module of ir.modules) {
    for (const { sentence_kind, sentence } of module.sentences) {
      if (sentence_kind !== "production") continue;
      const { emitted_name, declaration } = sentence.symbol;
      const [family, variant] = declaration?.segments.slice(-2) ?? [];
      if (family === "Scope" && variant === "Qualified") qualified = emitted_name;
      if (family === "YieldAbiList") abiLists.add(emitted_name);
      if (family === "Expr" && variant === "ParsedPostfixCall") {
        const slots = sentence.items.filter(({ item_kind }) => item_kind === "non_terminal");
        const index = slots.findIndex(({ field }) => field === "callee");
        assert.ok(index >= 0, "Missing Expr::ParsedPostfixCall.callee");
        postfixCallee.set(emitted_name, index);
      }
      if (family === "Expr" && variant === "Error") {
        selectors.set(emitted_name, [{ kind: "error", index: null }]);
      }
      const fields = family && variant ? forms[family]?.[variant] : undefined;
      if (!fields) continue;
      const slots = sentence.items.filter(({ item_kind }) => item_kind === "non_terminal");
      selectors.set(emitted_name, fields.map(({ kind, field, bareOnly }) => {
        const index = slots.findIndex((slot) => slot.field === field);
        assert.ok(index >= 0, `Missing ${family}::${variant}.${field}`);
        return { kind, index, bareOnly };
      }));
    }
  }
  assert.ok(qualified, "Missing the qualified scope declaration in Definition IR");
  const decoder = new TextDecoder("utf-8", { fatal: true });
  const parsed = parser.parseProgramWithProvenance({
    definition,
    moduleName: "STARSTREAM-SYNTAX-TERMS-SYNTAX",
    sort: "SourceFile",
    program: decoder.decode(bytes),
    includePrelude: true,
    programSourceName: sourceName,
  });
  assert.ok(parsed.status === "parsed", JSON.stringify(parsed));
  assert.equal(parsed.provenance.byteLength, bytes.length);
  assert.equal(parsed.provenance.sourceName, sourceName);
  const occurrences = new Map(parsed.provenance.occurrences.map(({ path, ...range }) => [path.join("."), range]));
  assert.equal(occurrences.size, parsed.provenance.occurrences.length);
  const fields: (Field & { path: number[] })[] = [];
  function visit(term: Term, path: number[], isPostfixCallee = false) {
    if (term.node === "KToken") return;
    assert.equal(term.node, "KApply");
    for (const { kind: fieldKind, index, bareOnly } of selectors.get(term.label.name) ?? []) {
      const kind = isPostfixCallee && fieldKind === "field-member" ? "method-member" : fieldKind;
      const child = index === null ? term : term.args[index];
      assert.ok(child, JSON.stringify({ kind, path, index }));
      if (child.node === "KApply" && ((bareOnly && child.label.name === qualified)
        || (kind === "yield-abi" && abiLists.has(child.label.name)))) continue;
      const childPath = index === null ? path : [...path, index];
      const occurrence = occurrences.get(childPath.join("."));
      assert.ok(occurrence, JSON.stringify({ kind, path: childPath, child }));
      const { startByte, endByte } = occurrence;
      assert.ok(startByte >= 0 && endByte > startByte && endByte <= bytes.length);
      fields.push({ kind, path: childPath, range: [startByte, endByte],
        spelling: decoder.decode(bytes.subarray(startByte, endByte)) });
    }
    const calleeIndex = postfixCallee.get(term.label.name);
    term.args.forEach((child, index) => visit(child, [...path, index], index === calleeIndex));
  }
  visit(parsed.kast.term, []);
  return fields;
}
