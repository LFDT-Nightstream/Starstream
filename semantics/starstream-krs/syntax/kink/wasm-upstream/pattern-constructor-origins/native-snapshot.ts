import assert from "node:assert/strict";
import { sourceOrder, type Form, type Identifier, type PatternOrigin, type Role } from "./origins";

type Node = { label: string; indent: number; children: Node[] };

// This exact native assertion uses the compiler AST's indented Debug output.
function debugTree(section: string) {
  const root: Node = { label: "AST", indent: -1, children: [] };
  const enclosing = [root];
  for (const line of section.split("\n")) {
    const label = line.trim();
    if (!label || /^[)\]}]+,?$/.test(label)) continue;
    const indent = line.length - line.trimStart().length;
    while (enclosing.at(-1)!.indent >= indent) enclosing.pop();
    const node: Node = { label, indent, children: [] };
    enclosing.at(-1)!.children.push(node);
    if (/[([{]$/.test(label)) enclosing.push(node);
  }
  return root;
}

export function nativePatternOrigins(section: string, source: Buffer): PatternOrigin[] {
  const output: PatternOrigin[] = [];
  const decoder = new TextDecoder("utf-8", { fatal: true });
  function identifier(node: Node): Identifier {
    assert.match(node.label, /\bIdentifier \{$/);
    const range = node.children.find(({ label }) => label.startsWith("span: "))?.label.match(/^span: (\d+)\.\.(\d+),$/);
    const name = node.children.find(({ label }) => label.startsWith("name: "));
    assert.ok(range && name, node.label);
    const [start, end] = [Number(range[1]), Number(range[2])];
    assert.ok(0 <= start && start < end && end <= source.length);
    const spelling = decoder.decode(source.subarray(start, end));
    assert.equal(JSON.parse(name.label.slice(6, -1)), spelling);
    return { spelling, range: [start, end] };
  }

  function pattern(node: Node, owner: Identifier | undefined, role: Role) {
    const form = node.label.replace(/^pattern: /, "");
    let parts: Node[] | undefined;
    let kind: Form | undefined;
    if (form === "Tuple {" || form === "Struct {") {
      kind = form === "Tuple {" ? "tuple-constructor" : "record-constructor";
      parts = node.children.find(({ label }) => label === "name: [")?.children;
      assert.ok(parts?.length, node.label);
    } else if (form === "Name(") {
      const names = node.children.find(({ label }) => label === "[")?.children;
      if (names && names.length > 1) {
        kind = "qualified-name";
        parts = names;
      }
    }
    if (parts && kind) {
      assert.ok(owner, "Expected a named callable in the frozen pattern cohort");
      output.push({ owner, role, form: kind, parts: parts.map(identifier) });
    }
    for (const child of node.children) pattern(child, owner, role);
  }

  function visit(node: Node, owner?: Identifier) {
    if (node.label === "FunctionDef {") {
      const name = node.children.find(({ label }) => label === "name: Identifier {");
      assert.ok(name, node.label);
      owner = identifier(name);
    }
    const role = node.label === "MatchArm {" ? "match-arm"
      : /\bVariableDeclaration \{$/.test(node.label) ? "let-binding" : undefined;
    for (const child of node.children) {
      if (role && child.label.startsWith("pattern: ")) {
        pattern(child, owner, role);
      } else {
        visit(child, owner);
      }
    }
  }
  visit(debugTree(section));
  return sourceOrder(output);
}
