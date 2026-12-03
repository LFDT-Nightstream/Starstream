import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { parseExactJson } from "../../../../../krs-run";
import { loadModuleGraph } from "../../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../run";
import type { ValueType } from "../../../../diagnostics-kink/wasm-upstream/checked-signatures/signatures";

type Sum = Extract<ValueType, { Enum: unknown }>["Enum"];
type Reference = { slot: number; ty: ValueType };
type Parameter = { Value: Reference & { name: string } } | { Parameter: Reference & { name: string } };
type Expression =
  | "Unit"
  | { Integer: { ty: string; value: number } }
  | { Boolean: { value: boolean } }
  | { ValueArgument: Reference }
  | { Argument: Reference }
  | { Local: Reference }
  | { Variant: { index: number; fields: Expression[]; ty: ValueType } }
  | { Call: { callee: { Local: { declaration: { Declared: { module: string; kind: string; name: string } } } };
    arguments: Expression[]; result: ValueType } };
type Body =
  | { Tail: { value: Expression } }
  | { Return: { value: Expression } }
  | { Discard: { value: Expression; next: Body } }
  | { MatchVariants: { subject: Expression; arms: (
    { Case: { index: number; bindings: { Field: Reference & { index: number } }[]; body: Body } } |
    { Default: { body: Body } }
  )[] } };
type Routine = { name: string; parameters: Parameter[]; result: ValueType; body: Body };
type Definition = { Helper: Routine } | { Script: Routine } | { Aggregate: unknown };
type Graph = { Modules: { entries: string[]; modules: { Module: { id: string; program: {
  Definitions: { definitions: Definition[] };
} } }[] } };
type Scope = { parameters: Map<number, number>; payload: Map<number, number> };
type Shape = string | { record: [string, Shape][] } | { sum: string; cases: [string, Shape[]][] };
type Fact = { type: Shape; [field: string]: unknown };

function sum(term: ValueType): Sum {
  assert.ok(typeof term !== "string" && "Enum" in term, "Expected a checked sum");
  return term.Enum;
}

function caseMembers(term: ValueType): ValueType[] {
  if (term === "Unit") return [];
  assert.ok(typeof term !== "string" && "Tuple" in term, "Expected a positional sum payload");
  const result: ValueType[] = [];
  for (let rest = term.Tuple.members; rest !== "End"; rest = rest.More.rest) result.push(rest.More.head);
  return result;
}

function typeFact(ty: ValueType): Shape {
  if (typeof ty === "string") {
    assert.match(ty, /^(Unit|Bool|I64)$/);
    return ty.toLowerCase();
  }
  if ("Record" in ty) return { record: ty.Record.fields.map(({ Named }) => [Named.name, typeFact(Named.ty)]) };
  const { representation, variants } = sum(ty);
  return { sum: representation, cases: variants.map(({ Case }) => [Case.name, caseMembers(Case.payload).map(typeFact)]) };
}

export function project(graph: Graph, entry: string) {
  const { entries, modules } = graph.Modules;
  assert.deepEqual(entries, [entry]);
  assert.equal(modules.length, 1);
  const { Module } = modules[0];
  assert.equal(Module.id, entry);
  const definitions = Module.program.Definitions.definitions;
  const helpers = new Set(definitions.flatMap(definition => "Helper" in definition ? [definition.Helper.name] : []));

  function expression(term: Expression, scope: Scope): Fact {
    if (term === "Unit") return { kind: "unit", type: "unit" };
    if ("Integer" in term) {
      assert.ok(Number.isSafeInteger(term.Integer.value));
      return { kind: "integer", type: typeFact(term.Integer.ty), value: String(term.Integer.value) };
    }
    if ("Boolean" in term) return { kind: "boolean", type: "bool", value: term.Boolean.value };
    if ("ValueArgument" in term || "Argument" in term) {
      const { slot, ty } = "ValueArgument" in term ? term.ValueArgument : term.Argument;
      const index = scope.parameters.get(slot);
      assert.notEqual(index, undefined, "Unbound parameter");
      return { kind: "parameter", index, type: typeFact(ty) };
    }
    if ("Local" in term) {
      const index = scope.payload.get(term.Local.slot);
      assert.notEqual(index, undefined, "Unbound payload slot");
      return { kind: "payload", index, type: typeFact(term.Local.ty) };
    }
    if ("Variant" in term) {
      const { index, fields, ty } = term.Variant;
      const selected = sum(ty).variants[index]?.Case;
      assert.ok(selected, "Invalid checked variant index");
      return { kind: "variant", index, type: typeFact(ty), fields: fields.map(field => expression(field, scope)) };
    }
    if ("Call" in term) {
      const { callee, arguments: args, result } = term.Call;
      const { module, name, kind } = callee.Local.declaration.Declared;
      assert.equal(module, entry);
      assert.equal(kind, "Helper");
      assert.ok(helpers.has(name), "Unknown checked helper target");
      return { kind: "call", target: name, type: typeFact(result), arguments: args.map(value => expression(value, scope)) };
    }
    throw new Error("Unsupported checked sum expression");
  }

  function body(term: Body, scope: Scope): unknown {
    if ("Tail" in term) return { tail: expression(term.Tail.value, scope) };
    if ("Return" in term) return { return: expression(term.Return.value, scope) };
    if ("Discard" in term) return { discard: expression(term.Discard.value, scope), next: body(term.Discard.next, scope) };
    const { subject, arms } = term.MatchVariants;
    return { match: expression(subject, scope), arms: arms.map(arm => {
      if ("Default" in arm) return { default: body(arm.Default.body, scope) };
      const { bindings, index, body: branch } = arm.Case;
      const payload = new Map(scope.payload);
      const fields = bindings.map(({ Field }) => {
        assert.ok(!payload.has(Field.slot), "Repeated payload slot");
        payload.set(Field.slot, Field.index);
        return { field: Field.index, type: typeFact(Field.ty) };
      });
      return { index, fields, body: body(branch, { ...scope, payload }) };
    }) };
  }

  return definitions.flatMap(definition => {
    if ("Aggregate" in definition) return [];
    const { name, parameters, result, body: routineBody } = "Helper" in definition ? definition.Helper : definition.Script;
    const scope: Scope = { parameters: new Map(), payload: new Map() };
    const inputs = parameters.map((parameter, index) => {
      const { name, ty, slot } = "Parameter" in parameter ? parameter.Parameter : parameter.Value;
      assert.ok(!scope.parameters.has(slot), "Repeated parameter slot");
      scope.parameters.set(slot, index);
      return [name, typeFact(ty)];
    });
    return [{ name, parameters: inputs, result: typeFact(result), body: body(routineBody, scope) }];
  });
}

if (import.meta.main) {
  const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
    protocol: string; inputs: { source: { $hex: string }; entry_path: string };
  };
  assert.equal(protocol, "kink-implementation/6");
  const entry = inputs.entry_path;
  assert.ok(entry === "let_else.star" || entry === "option_result.star");
  const repository = resolve(import.meta.dir, "../../../../../../..");
  const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
  const original = Bun.spawnSync(["git", "show", `${revision}:starstream-to-wasm/tests/inputs/${entry}`], { cwd: repository });
  assert.equal(original.exitCode, 0, original.stderr.toString());
  assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), original.stdout);

  let facts: unknown;
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_CHECKED_PRELUDE_ORACLE ?? join(import.meta.dir, ".native-oracle");
    const result = Bun.spawnSync([oracle], { stdin: original.stdout });
    assert.equal(result.exitCode, 0, result.stderr.toString());
    facts = JSON.parse(result.stdout.toString());
  } else {
    const directory = await mkdtemp(join(tmpdir(), "starstream-checked-prelude-"));
    try {
      const file = join(directory, entry);
      await Bun.write(file, original.stdout);
      facts = project(elaborateGraph(loadModuleGraph(file)) as Graph, entry);
    } finally {
      await rm(directory, { recursive: true, force: true });
    }
  }
  const diagnostic = JSON.stringify(facts, (_key, value) => {
    if (value === null || typeof value !== "object" || Array.isArray(value)) return value;
    return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
  });
  console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
}
