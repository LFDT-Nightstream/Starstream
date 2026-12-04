import assert from "node:assert/strict";
import { basename, join, resolve } from "node:path";

type Range = [number, number];
type Role = "match-arm" | "binding-fallback";
type Routine = { name: string; range: Range };
type Block = { owner: Routine; role: Role; range: Range };
type DebugNode = { label: string; indent: number; children: DebugNode[] };
type Term = { node: "KApply"; label: { name: string }; args: Term[] } | { node: "KToken"; token: string };
type Occurrence = { path: number[]; startByte: number; endByte: number };
type Parser = {
  initSync: (wasm: ArrayBuffer) => void;
  parseProgramWithProvenance: (options: {
    definition: string; moduleName: string; sort: string; program: string;
    includePrelude: boolean; programSourceName: string;
  }) => { status: "parsed"; kast: { term: Term }; provenance: {
    sourceName: string; byteLength: number; occurrences: Occurrence[];
  } } | { status: "parse-error"; error: unknown };
};
type Production = { symbol: { emitted_name: string; declaration?: { segments: string[] } };
  items: { item_kind: string; field?: string }[] };
type ParserIr = { modules: { sentences: { sentence_kind: string; sentence: Production }[] }[] };
type Fields = { family: string; variant: string; slots: (string | undefined)[] };

const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
const repository = resolve(import.meta.dir, "../../../../../..");
const sha256 = (bytes: Buffer) => Bun.CryptoHasher.hash("sha256", bytes, "hex");
const decoder = new TextDecoder("utf-8", { fatal: true });
const delimiters = { "match-arm": 0x2c, "binding-fallback": 0x3b };

function pinnedFile(path: string) {
  const git = Bun.spawnSync(["git", "-C", repository, "show", `${pin}:${path}`]);
  assert.equal(git.exitCode, 0, git.stderr.toString());
  return git.stdout;
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: { entry_path: string; source: { $hex: string } };
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^inputs\/[a-z_]+\.star$/);
const source = pinnedFile(`starstream-to-wasm/tests/${inputs.entry_path}`);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), source);

function select(owner: Routine, role: Role, range: Range, blocks: Block[]) {
  const [start, end] = range;
  assert.ok(start >= 0 && end > start && end <= source.length);
  if (source[end] !== delimiters[role]) return;
  assert.equal(source[start], 0x7b, `Expected an unpadded opening brace at ${start}`);
  assert.equal(source[end - 1], 0x7d, `Expected an unpadded closing brace before ${end}`);
  blocks.push({ owner, role, range });
}

// The frozen snapshot contains the Rust Debug AST with indentation marking
// direct fields. Keep syntax roles and exact spans from that assertion.
function debugTree(section: string): DebugNode {
  const root: DebugNode = { label: "AST", indent: -1, children: [] };
  const parents = [root];
  for (const line of section.split("\n")) {
    const label = line.trim();
    if (!label || /^[)\]}]+,?$/.test(label)) continue;
    const indent = line.length - line.trimStart().length;
    while (parents.at(-1)!.indent >= indent) parents.pop();
    const node: DebugNode = { label, indent, children: [] };
    parents.at(-1)!.children.push(node);
    if (/[([{]$/.test(label)) parents.push(node);
  }
  return root;
}

function child(node: DebugNode, label: string) {
  const result = node.children.find(value => value.label === label);
  assert.ok(result, `${node.label} has no ${label}`);
  return result;
}

function nativeSpan(node: DebugNode): Range {
  const span = node.children.find(value => value.label.startsWith("span: "));
  const fields = span?.label.match(/^span: (\d+)\.\.(\d+),$/);
  assert.ok(fields, node.label);
  return [Number(fields[1]), Number(fields[2])];
}

async function nativeBlocks() {
  const { completion_target_snapshot_wrappers: receipt } = Bun.TOML.parse(
    await Bun.file(join(repository, "semantics/starstream-krs/docs/native-baseline.toml")).text(),
  ) as { completion_target_snapshot_wrappers: {
    starstream: string; suite: string; wrapper_sha256: string; log_sha256: string;
    environment: { INSTA_UPDATE: string }; passed: string[];
  } };
  assert.equal(receipt.starstream, pin);
  assert.equal(receipt.suite, "starstream-to-wasm/snapshots");
  assert.equal(receipt.environment.INSTA_UPDATE, "no");
  assert.ok(receipt.passed.includes("inputs"));
  assert.equal(receipt.wrapper_sha256, sha256(pinnedFile("starstream-to-wasm/tests/snapshots.rs")));
  assert.equal(receipt.log_sha256, "b3d897992f3549e498e4f5820bff8362d5f23c64fc9344ae8c354a17f1ff18c9");
  const snapshot = pinnedFile(`starstream-to-wasm/tests/snapshots/inputs@${basename(inputs.entry_path)}.snap`);
  const sections = snapshot.toString().split("==== AST ====\n");
  assert.equal(sections.length, 2, inputs.entry_path);
  const blocks: Block[] = [];
  function visit(node: DebugNode, owner?: Routine) {
    if (node.label === "FunctionDef {") {
      const nameNode = child(node, "name: Identifier {");
      const range = nativeSpan(nameNode);
      const name = decoder.decode(source.subarray(...range));
      child(nameNode, `name: ${JSON.stringify(name)},`);
      owner = { name, range };
    }
    if (node.label === "MatchArm {") {
      assert.ok(owner);
      select(owner, "match-arm", nativeSpan(child(node, "body: Block {")), blocks);
    }
    if (/\bVariableDeclaration \{$/.test(node.label)) {
      const fallback = node.children.find(value => value.label === "else_branch: Some(");
      if (fallback) {
        assert.ok(owner);
        select(owner, "binding-fallback", nativeSpan(child(fallback, "Block {")), blocks);
      }
    }
    for (const value of node.children) visit(value, owner);
  }
  visit(debugTree(sections[1]!.split("\n==== ")[0]!));
  return blocks;
}

async function typedBlocks() {
  const { STARSTREAM_KRS_PROVENANCE_BINDINGS: bindings, STARSTREAM_KRS_PROVENANCE_WASM: wasm,
    STARSTREAM_KRS_PARSE_IR: ir, STARSTREAM_KRS_PARSE_DEFINITION: definition } = Bun.env;
  assert.ok(bindings && wasm && ir && definition, "Set the typed parser bindings, Wasm, Definition IR, and K definition");
  const parser: Parser = await import(bindings);
  parser.initSync(await Bun.file(wasm).arrayBuffer());
  const { modules } = await Bun.file(ir).json() as ParserIr;
  const forms = new Map<string, Fields>();
  for (const { sentences } of modules) {
    for (const { sentence_kind, sentence } of sentences) {
      if (sentence_kind !== "production") continue;
      const [family, variant] = sentence.symbol.declaration?.segments.slice(-2) ?? [];
      if (!family || !variant) continue;
      forms.set(sentence.symbol.emitted_name, { family, variant,
        slots: sentence.items.filter(({item_kind}) => item_kind === "non_terminal").map(({field}) => field) });
    }
  }

  const parsed = parser.parseProgramWithProvenance({
    definition: await Bun.file(definition).text(), program: decoder.decode(source),
    moduleName: "STARSTREAM-SYNTAX-TERMS-SYNTAX", sort: "SourceFile", includePrelude: true,
    programSourceName: inputs.entry_path,
  });
  assert.ok(parsed.status === "parsed", JSON.stringify(parsed));
  assert.equal(parsed.provenance.sourceName, inputs.entry_path);
  assert.equal(parsed.provenance.byteLength, source.length);
  const ranges = new Map(parsed.provenance.occurrences.map(({ path, startByte, endByte }) =>
    [path.join("."), [startByte, endByte] as Range]));
  assert.equal(ranges.size, parsed.provenance.occurrences.length);
  const blocks: Block[] = [];

  function span(path: number[]) {
    const range = ranges.get(path.join("."));
    assert.ok(range, `No source range at typed occurrence ${path.join(".")}`);
    return range;
  }

  function visit(term: Term, path: number[], owner?: Routine) {
    if (term.node !== "KApply") return;
    const form = forms.get(term.label.name);
    function index(field: string) {
      const slot = form?.slots.indexOf(field) ?? -1;
      assert.ok(slot >= 0, `No typed field ${term.label.name}.${field}`);
      return slot;
    }
    if (form?.family === "Declaration" && /^(?:Function|Script)(?:WithoutParameters)?$/.test(form.variant)) {
      const nameSlot = index("name");
      const nameTerm = term.args[nameSlot];
      assert.ok(nameTerm?.node === "KToken");
      const range = span([...path, nameSlot]);
      assert.equal(nameTerm.token, decoder.decode(source.subarray(...range)));
      owner = { name: nameTerm.token, range };
    }
    const role = form?.family === "ArmSyntax" && form.variant === "Arm" ? "match-arm"
      : form?.family === "Block" && form.slots.includes("fallback") ? "binding-fallback" : undefined;
    if (role) {
      assert.ok(owner);
      const bodySlot = index(role === "match-arm" ? "body" : "fallback");
      const body = term.args[bodySlot];
      assert.ok(body?.node === "KApply");
      assert.equal(forms.get(body.label.name)?.family, "BracedBlockSyntax");
      select(owner, role, span([...path, bodySlot]), blocks);
    }
    term.args.forEach((value, slot) => visit(value, [...path, slot], owner));
  }
  visit(parsed.kast.term, []);
  return blocks;
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const blocks = mode === "--native" ? await nativeBlocks() : await typedBlocks();
const ordinals = new Map<string, number>();
const observation = {
  source_sha256: sha256(source),
  blocks: blocks.sort((a, b) => a.range[0] - b.range[0]).map(block => {
    const key = `${block.owner.range[0]}:${block.role}`;
    const ordinal = (ordinals.get(key) ?? 0) + 1;
    ordinals.set(key, ordinal);
    return { ...block, ordinal };
  }),
};
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
