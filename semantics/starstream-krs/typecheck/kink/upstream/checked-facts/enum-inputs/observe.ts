import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

const workspace = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(workspace, "../..");
const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";

type Scalar = "Unit" | "Bool" | "I64";
type Members = "End" | { More: { head: Scalar; rest: Members } };
type VariantType = { Case: { name: string; payload: "Unit" | { Tuple: { members: Members } } } };
type EnumType = { Enum: { variants: VariantType[] } };
type NamedEnum = { name: string; shape: EnumType };
type Parameter = { Value: { name: string; slot: number; ty: EnumType } };
type Argument = { Integer?: { ty: "I64"; value: number }; Boolean?: { value: boolean } };
type Constructor = { Variant: { index: number; fields: Argument[]; ty: EnumType } };
type Helper = { name: string; parameters: Parameter[]; result: Scalar };
type Target = { Local: { declaration: { Declared: { kind: string; module: string; name: string } } } };
type Call = { Call: { callee: Target; arguments: Constructor[]; result: Scalar } };
type Body = { Discard: { value: Call; next: Body } } | { Tail: { value: Call | "Unit" } };
type Definition = { Aggregate: NamedEnum } | { Helper: Helper } | { Script: { name: string; body: Body } };
type Graph = { Modules: { modules: { Module: { id: string; program: {
  Definitions: { definitions: Definition[] };
} } }[] } };

function members(list: Members) {
  const result: string[] = [];
  for (let rest = list; rest !== "End"; rest = rest.More.rest) result.push(rest.More.head.toLowerCase());
  return result;
}

function layout({ Enum: { variants } }: EnumType) {
  return variants.map(({ Case: { name, payload } }, index) => ({
    index, name, payload: payload === "Unit" ? { kind: "unit" }
      : { kind: "tuple", members: members(payload.Tuple.members) },
  }));
}
type Layout = ReturnType<typeof layout>;

function project(graph: Graph, entry: string) {
  const [node, ...rest] = graph.Modules.modules;
  assert.deepEqual(rest, []);
  assert.equal(node.Module.id, entry);
  const definitions = node.Module.program.Definitions.definitions;
  const declarations = definitions.flatMap(definition => "Aggregate" in definition
    ? [{ name: definition.Aggregate.name, variants: layout(definition.Aggregate.shape) }] : []);
  function declaration(type: EnumType): { name: string; variants: Layout } {
    const comparable = JSON.stringify(layout(type));
    const matches = declarations.filter(({ variants }) => JSON.stringify(variants) === comparable);
    assert.equal(matches.length, 1, "Expected a unique declared layout in this fixture");
    return matches[0];
  }
  const helpers = definitions.flatMap(definition => {
    if (!("Helper" in definition)) return [];
    const { name, parameters, result } = definition.Helper;
    return [{
      name, parameters: parameters.map(({ Value: { name, slot, ty } }, index) => {
        assert.equal(slot, index);
        return { name, type: { enum: declaration(ty).name } };
      }),
      result: result.toLowerCase(),
    }];
  });
  function constructor({ Variant: { index, fields, ty } }: Constructor) {
    const owner = declaration(ty);
    const variant = owner.variants[index];
    assert.ok(variant);
    assert.equal(variant.payload.kind, "tuple");
    const payload = fields.map(field => {
      if (field.Boolean) return { type: "bool", value: field.Boolean.value };
      assert.ok(field.Integer);
      assert.ok(Number.isSafeInteger(field.Integer.value));
      return { type: field.Integer.ty.toLowerCase(), value: field.Integer.value.toString() };
    });
    assert.deepEqual(payload.map(({ type }) => type), variant.payload.members);
    return { enum: owner.name, variant: variant.name, index, payload };
  }
  function call({ Call: { callee, arguments: args, result } }: Call) {
    const target = callee.Local.declaration.Declared;
    assert.equal(target.kind, "Helper");
    assert.equal(target.module, entry);
    assert.ok(helpers.some(({ name }) => name === target.name), "Expected a checked helper target");
    return { target: target.name, arguments: args.map(constructor), result: result.toLowerCase() };
  }
  function calls(body: Body): ReturnType<typeof call>[] {
    if ("Discard" in body) return [call(body.Discard.value), ...calls(body.Discard.next)];
    return body.Tail.value === "Unit" ? [] : [call(body.Tail.value)];
  }
  const scripts = definitions.flatMap(definition => "Script" in definition
    ? [{ name: definition.Script.name, calls: calls(definition.Script.body) }] : []);
  assert.equal(definitions.length, declarations.length + helpers.length + scripts.length);
  return { declarations, helpers, scripts };
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: { source: { $hex: string }; entry_path: string };
};
assert.equal(protocol, "kink-implementation/6");
const entry = inputs.entry_path;
assert.ok(entry === "enum_simple.star" || entry === "enum.star");
const original = Bun.spawnSync(["git", "show", `${revision}:starstream-to-wasm/tests/inputs/${entry}`],
  { cwd: repository, stdout: "pipe", stderr: "pipe" });
assert.equal(original.exitCode, 0, original.stderr.toString());
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), original.stdout);

async function observe() {
  if (Bun.argv[2] === "--native") {
    const oracle = Bun.env.STARSTREAM_CHECKED_ENUM_ORACLE ?? join(import.meta.dir, ".native-oracle");
    const result = Bun.spawnSync([oracle], { stdin: original.stdout });
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString());
  }
  const [{ loadModuleGraph }, { elaborateGraph }] = await Promise.all([
    import(join(workspace, "syntax/module-graph.ts")),
    import(join(workspace, "typecheck/run.ts")),
  ]);
  const directory = await mkdtemp(join(tmpdir(), "starstream-checked-enum-input-"));
  try {
    const path = join(directory, entry);
    await Bun.write(path, original.stdout);
    return project(elaborateGraph(loadModuleGraph(path)) as Graph, entry);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

const facts = await observe();
const diagnostic = JSON.stringify(facts, (_key, value) => {
  if (value === null || typeof value !== "object" || Array.isArray(value)) return value;
  return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
