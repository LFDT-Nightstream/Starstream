import assert from "node:assert/strict";
import { inSourceOrder, type Owner, type Range, type Spelling, type TypeOrigins } from "./origins";

type Node = { label: string; indent: number; children: Node[]; parent?: Node };

// The original Rust assertion stores the pretty-printed AST. Its nested
// constructors and direct fields are indented by the Debug implementation.
function tree(section: string) {
  const root: Node = { label: "AST", indent: -1, children: [] };
  const parents = [root];
  for (const line of section.split("\n")) {
    const label = line.trim();
    if (!label || /^[)\]}]+,?$/.test(label)) continue;
    const indent = line.length - line.trimStart().length;
    while (parents.at(-1)!.indent >= indent) parents.pop();
    const parent = parents.at(-1)!;
    const node = { label, indent, children: [], parent };
    parent.children.push(node);
    if (/[([{]$/.test(label)) parents.push(node);
  }
  return root;
}

function* descend(node: Node): Generator<Node> {
  yield node;
  for (const child of node.children) yield* descend(child);
}

function ancestors(node: Node) {
  const result = [];
  for (let parent = node.parent; parent; parent = parent.parent) result.push(parent);
  return result;
}

function span(node: Node): Range {
  const field = node.children.find(child => child.label.startsWith("span: "));
  const range = field?.label.match(/^span: (\d+)\.\.(\d+),$/);
  assert.ok(range, node.label);
  return [Number(range[1]), Number(range[2])];
}

export function snapshotOrigins(section: string, source: Buffer): TypeOrigins {
  const identifiers: TypeOrigins["identifiers"] = [];
  const tuples: TypeOrigins["tuples"] = [];

  function identifier(node: Node): Spelling {
    assert.match(node.label, /\bIdentifier \{$/);
    const range = span(node);
    const spelling = source.subarray(...range).toString();
    const name = node.children.find(child => child.label.startsWith("name: "));
    assert.ok(name);
    assert.equal(JSON.parse(name.label.slice(6, -1)), spelling);
    return { spelling, range };
  }

  function ownerOf(node: Node): Owner {
    const enclosing = ancestors(node);
    const labels = enclosing.map(node => node.label);
    const named = (kind: string, node: Node): Owner => {
      const id = node.children.find(child => child.label === "name: Identifier {");
      assert.ok(id, node.label);
      return { kind, ...identifier(id) };
    };
    const signature = labels.includes("AbiMethodDecl {") ? "ABI method"
      : labels.includes("EffectDef {") ? "effect" : labels.includes("EventDef {") ? "event" : "callable";
    const formal = enclosing.find(node => node.label === "FunctionParam {");
    if (formal) return named(`${signature} formal`, formal);
    if (labels.includes("return_type: Some(")) {
      const callable = enclosing.find(node => ["FunctionDef {", "AbiMethodDecl {", "EffectDef {"].includes(node.label));
      assert.ok(callable);
      return named(`${signature} result`, callable);
    }
    const field = enclosing.find(node => node.label === "StructField {");
    if (field) return named(labels.includes("EnumVariant {") ? "variant record field" : "record field", field);
    const variant = enclosing.find(node => node.label === "EnumVariant {");
    if (variant) return named("variant tuple field", variant);
    const storage = enclosing.find(node => node.label === "TokenGlobal {" || node.label === "UtxoGlobal {");
    if (storage) return named(storage.label.startsWith("Token") ? "token storage field" : "UTXO storage field", storage);
    const binding = enclosing.find(node => /\bVariableDeclaration \{$/.test(node.label));
    if (binding) {
      const pattern = binding.children.find(child => child.label === "pattern: Name(");
      assert.ok(pattern, "Expected a scalar local annotation in the original fixture");
      const id = [...descend(pattern)].find(child => child.label === "Identifier {");
      assert.ok(id);
      return { kind: "local annotation", ...identifier(id) };
    }
    throw new Error(`Unknown original written type owner: ${labels.slice(0, 5).join(" > ")}`);
  }

  for (const node of descend(tree(section))) {
    if (/\bNamed \{$/.test(node.label)) {
      const names = node.children.find(child => child.label === "name: [");
      if (names && node.children.some(child => child.label.startsWith("generics: "))) {
        const owner = ownerOf(node);
        identifiers.push(...names.children.map(name => ({ owner, ...identifier(name) })));
      }
    }
    if (/\bTuple \{$/.test(node.label) && node.children.some(child => child.label === "items: [")) {
      const range = span(node);
      tuples.push({ owner: ownerOf(node), range, spelling: source.subarray(...range).toString() });
    }
  }
  return { identifiers: inSourceOrder(identifiers), tuples: inSourceOrder(tuples) };
}
