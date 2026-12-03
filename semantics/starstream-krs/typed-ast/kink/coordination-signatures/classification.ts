import assert from "node:assert/strict";
import { checkedScripts, type ValueType } from "../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";

type Scalar = "bool" | "s8" | "s16" | "s32" | "s64" | "u8" | "u16" | "u32" | "u64" | "utxo" | "token";
export type ScriptValueType =
  | Scalar
  | { tuple: ScriptValueType[] }
  | { record: [string, ScriptValueType][] }
  | { variant: [string, ScriptValueType | null][] }
  | { option: ScriptValueType }
  | { result: { ok: ScriptValueType | null; err: ScriptValueType | null } };
type Classified = { type: ScriptValueType; hasHandles: boolean };
export type ScriptSignature = { name: string; parameters: [string, Classified][]; results: Classified[] };

type EnumType = Extract<ValueType, { Enum: unknown }>["Enum"];
type Members = Extract<ValueType, { Tuple: unknown }>["Tuple"]["members"];

function spelling(name: string): string {
  assert.match(name, /^[A-Za-z][A-Za-z0-9_]*$/);
  return name.replace(/([a-z])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

function members(shape: Members): ValueType[] {
  const types: ValueType[] = [];
  for (let rest = shape; rest !== "End"; rest = rest.More.rest) types.push(rest.More.head);
  return types;
}

function tuple(types: ValueType[]): ScriptValueType | null {
  const fields = types.flatMap(term => {
    const type = componentType(term);
    return type === null ? [] : [type];
  });
  return fields.length === 0 ? null : { tuple: fields };
}

function builtinPayload(payload: ValueType): ScriptValueType {
  assert.ok(typeof payload === "object" && "Tuple" in payload, "Expected one builtin sum argument");
  const [term, ...extra] = members(payload.Tuple.members);
  assert.ok(term !== undefined && extra.length === 0, "Expected one builtin sum argument");
  const type = componentType(term);
  assert.ok(type !== null, "Expected a component-representable builtin sum argument");
  return type;
}

function variantPayload(payload: ValueType): ScriptValueType | null {
  if (typeof payload === "object" && "Record" in payload) {
    // The component ABI uses positional payloads for named source variant fields.
    return tuple(payload.Record.fields.map(({ Named }) => Named.ty));
  }
  return componentType(payload);
}

function sum({ representation, variants }: EnumType): ScriptValueType {
  if (representation === "Variant") {
    return { variant: variants.map(({ Case }) => [spelling(Case.name), variantPayload(Case.payload)]) };
  }
  assert.equal(variants.length, 2);
  const [{ Case: first }, { Case: second }] = variants;
  if (representation === "Option") {
    assert.equal(first.payload, "Unit");
    return { option: builtinPayload(second.payload) };
  }
  assert.equal(representation, "Result");
  const resultBranch = (payload: ValueType) => payload === "Unit" ? null : builtinPayload(payload);
  return { result: { ok: resultBranch(first.payload), err: resultBranch(second.payload) } };
}

const scalars = {
  Bool: "bool", I8: "s8", I16: "s16", I32: "s32", I64: "s64",
  U8: "u8", U16: "u16", U32: "u32", U64: "u64", AnyUtxo: "utxo", AnyToken: "token",
} as const;

function componentType(term: ValueType): ScriptValueType | null {
  if (term === "Unit") return null;
  if (typeof term === "string") {
    const type = scalars[term as keyof typeof scalars];
    assert.ok(Object.hasOwn(scalars, term), `Unsupported script value type ${term}`);
    return type;
  }
  if ("Tuple" in term) return tuple(members(term.Tuple.members));
  if ("Record" in term) return {
    record: term.Record.fields.flatMap(({ Named }) => {
      const field = componentType(Named.ty);
      return field === null ? [] : [[spelling(Named.name), field]];
    }),
  };
  if ("Enum" in term) return sum(term.Enum);
  if ("ConcreteToken" in term) return "token";
  if ("Resource" in term || "Abi" in term) return "utxo";
  throw Error("Unsupported script value type " + JSON.stringify(term));
}

function hasHandles(type: ScriptValueType | null): boolean {
  if (type === null) return false;
  if (typeof type === "string") return type === "utxo" || type === "token";
  if ("tuple" in type) return type.tuple.some(hasHandles);
  if ("record" in type) return type.record.some(([, field]) => hasHandles(field));
  if ("variant" in type) return type.variant.some(([, payload]) => hasHandles(payload));
  if ("option" in type) return hasHandles(type.option);
  return hasHandles(type.result.ok) || hasHandles(type.result.err);
}

function classified(type: ScriptValueType): Classified {
  return { type, hasHandles: hasHandles(type) };
}

export function classifyCheckedScripts(end: Parameters<typeof checkedScripts>[0]): ScriptSignature[] {
  return checkedScripts(end).map(({ name, parameters, result }) => {
    const output = componentType(result);
    return {
      name: spelling(name),
      parameters: parameters.flatMap(parameter => {
        if ("Resource" in parameter) return [[spelling(parameter.Resource.name), classified("utxo")]];
        const { name, ty } = "Parameter" in parameter ? parameter.Parameter : parameter.Value;
        const type = componentType(ty);
        return type === null ? [] : [[spelling(name), classified(type)]];
      }),
      results: output === null ? [] : [classified(output)],
    };
  });
}
