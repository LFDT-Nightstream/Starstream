import assert from "node:assert/strict";

export type Shape = string | { record: [string, Shape][] } | { tuple: Shape[] }
  | { variant: [string, Shape | null][] } | { option: Shape };
type TypeRef = string | number;
type WitKind = string | { record: { fields: { name: string; type: TypeRef }[] } }
  | { tuple: { types: TypeRef[] } } | { variant: { cases: { name: string; type: TypeRef | null }[] } }
  | { option: TypeRef } | { type: TypeRef };
type WitType = { name: string | null; owner: { world?: number } | null; kind: WitKind };
export type WitResolve = {
  worlds: { imports: Record<string, { type?: number }> }[];
  types: WitType[];
};

function shape(ref: TypeRef, wit: WitResolve): Shape {
  if (typeof ref === "string") {
    assert.match(ref, /^(bool|[su](8|16|32|64))$/, `Unsupported original WIT carrier ${ref}`);
    return ref.replace(/^s/, "i");
  }
  const definition = wit.types[ref];
  assert.ok(definition, `Missing resolved WIT type ${ref}`);
  const { kind } = definition;
  assert.ok(typeof kind === "object", `Unsupported WIT type kind for ${definition.name}`);
  if ("type" in kind) return shape(kind.type, wit);
  if ("record" in kind) return { record: kind.record.fields.map(field => [field.name, shape(field.type, wit)]) };
  if ("tuple" in kind) return { tuple: kind.tuple.types.map(type => shape(type, wit)) };
  if ("variant" in kind) return {
    variant: kind.variant.cases.map(arm => [arm.name, arm.type === null ? null : shape(arm.type, wit)]),
  };
  return { option: shape(kind.option, wit) };
}

export function namedWitShapes(wit: WitResolve, world: number): Record<string, Shape> {
  const entry = wit.worlds[world];
  assert.ok(entry);
  const declarations: Record<string, Shape> = {};
  // The component decoder stores world-level WIT type definitions in the world import table.
  for (const [name, item] of Object.entries(entry.imports)) {
    if (item.type === undefined) continue;
    const type = wit.types[item.type];
    assert.ok(type, name);
    if (type.owner?.world !== world || typeof type.kind === "string"
      || !("record" in type.kind || "variant" in type.kind)) continue;
    assert.equal(type.name, name);
    declarations[name] = shape(item.type, wit);
  }
  return declarations;
}
