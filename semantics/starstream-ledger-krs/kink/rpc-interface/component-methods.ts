import assert from "node:assert/strict";

type Ref = string | number;
type Kind = string | {
  type?: number;
  option?: Ref;
  tuple?: { types: Ref[] };
  result?: { ok?: Ref | null; err?: Ref | null };
  handle?: { borrow?: number; own?: number };
};

type FunctionType = {
  name: string;
  kind: string | { method?: number; "async-method"?: number };
  params: { name: string; type: Ref }[];
  result?: Ref | null;
};

type InterfaceType = {
  name: string | null;
  package: number | null;
  types: Record<string, number>;
  functions: Record<string, FunctionType>;
};

type DecodedWit = {
  worlds: { name: string; exports: Record<string, { interface?: { id: number } }> }[];
  interfaces: InterfaceType[];
  packages: { name: string; interfaces: Record<string, number> }[];
  types: { name: string | null; kind: Kind; owner: { interface?: number } | null }[];
};

type Resource =
  { Instance: { instance: string; name: string } } |
  { Imported: { package: string; interface: string; name: string } };
type ValueType = "Boolean" |
  { Signed: { width: number } } |
  { Unsigned: { width: number } } |
  { Option: { element: ValueType } } |
  { Result: { ok: Slot; err: Slot } } |
  { Tuple: { members: ValueType[] } } |
  { Handle: { access: "Borrow" | "Own"; resource: Resource } } |
  { Other: { kind: string } };
type Slot = "Absent" | { Present: { ty: ValueType } };
type Parameter = { Parameter: { name: string; ty: ValueType } };
type FunctionFields = { name: string; parameters: Parameter[]; result: Slot };
type ExportedMethod = { Method: FunctionFields & { mode: "Sync" | "Async"; receiver: ValueType } };
export type Instances = { Instance: { name: string; methods: ExportedMethod[] } }[];
type PublicMethod = { Freestanding: FunctionFields };
export type PolicyResult =
  { Derived: { instances: { Instance: { name: string; methods: PublicMethod[] } }[] } } |
  { UnsupportedParameter: { instance: string; method: string; parameter: string } };

function decodeWit(component: Uint8Array): DecodedWit {
  const decoded = Bun.spawnSync([Bun.env.WASM_TOOLS ?? "wasm-tools", "component", "wit", "--json"], { stdin: component });
  assert.equal(decoded.exitCode, 0, decoded.stderr.toString());
  return JSON.parse(decoded.stdout.toString()) as DecodedWit;
}

function resolveAlias(ref: number, wit: DecodedWit): number {
  const { kind } = wit.types[ref];
  return typeof kind === "object" && kind.type !== undefined
    ? resolveAlias(kind.type, wit)
    : ref;
}

function resource(ref: number, wit: DecodedWit, exports: ReadonlyMap<number, string>): Resource {
  const { kind, owner, name } = wit.types[resolveAlias(ref, wit)];
  assert.equal(kind, "resource");
  assert.ok(owner?.interface !== undefined && name);
  const exported = exports.get(owner.interface);
  if (exported !== undefined) return { Instance: { instance: exported, name } };
  const iface = wit.interfaces[owner.interface];
  assert.ok(iface.package !== null && iface.name);
  return { Imported: { package: wit.packages[iface.package].name, interface: iface.name, name } };
}

function typeDecoder(wit: DecodedWit, exports: ReadonlyMap<number, string>) {
  function valueType(ref: Ref): ValueType {
    if (typeof ref === "string") {
      if (ref === "bool") return "Boolean";
      const integer = /^([su])(8|16|32|64)$/.exec(ref);
      if (integer) {
        const width = Number(integer[2]);
        return integer[1] === "s" ? { Signed: { width } } : { Unsigned: { width } };
      }
      return { Other: { kind: ref } };
    }
    const { kind } = wit.types[resolveAlias(ref, wit)];
    if (typeof kind === "string") return { Other: { kind } };
    if (kind.option !== undefined) return { Option: { element: valueType(kind.option) } };
    if (kind.tuple) return { Tuple: { members: kind.tuple.types.map(valueType) } };
    if (kind.result) return { Result: { ok: slot(kind.result.ok), err: slot(kind.result.err) } };
    if (kind.handle) {
      const { handle } = kind;
      const ref = handle.borrow ?? handle.own;
      assert.ok(ref !== undefined);
      return { Handle: { access: handle.borrow === undefined ? "Own" : "Borrow", resource: resource(ref, wit, exports) } };
    }
    const [tag] = Object.keys(kind);
    assert.ok(tag, "Expected a component type constructor");
    return { Other: { kind: tag } };
  }

  function slot(ref?: Ref | null): Slot {
    return ref == null ? "Absent" : { Present: { ty: valueType(ref) } };
  }

  function parameter({ name, type }: { name: string; type: Ref }): Parameter {
    return { Parameter: { name, ty: valueType(type) } };
  }

  return { valueType, parameter, slot };
}

export function componentMethods(component: Uint8Array): Instances {
  const wit = decodeWit(component);
  const root = wit.worlds.find(({ name }) => name === "root");
  assert.ok(root, "Expected a decoded root component");
  const exports = new Map(Object.entries(root.exports).flatMap(([name, item]) =>
    item.interface ? [[item.interface.id, name] as const] : []));
  const { valueType, parameter, slot } = typeDecoder(wit, exports);
  const instances: Instances = [];
  const prefix = "[method]utxo.";
  for (const [id, name] of exports) {
    const { types, functions } = wit.interfaces[id];
    const utxo = types.utxo;
    if (utxo === undefined || wit.types[utxo].kind !== "resource") continue;
    const methods: ExportedMethod[] = [];
    for (const fn of Object.values(functions)) {
      if (!fn.name.startsWith(prefix)) continue;
      assert.ok(typeof fn.kind === "object", "Expected a resource method");
      const mode = fn.kind["async-method"] === undefined ? "Sync" : "Async";
      assert.equal(fn.kind.method ?? fn.kind["async-method"], utxo);
      const [receiver, ...parameters] = fn.params;
      assert.equal(receiver?.name, "self");
      const receiverType = valueType(receiver.type);
      assert.deepEqual(receiverType, { Handle: { access: "Borrow", resource: { Instance: { instance: name, name: "utxo" } } } });
      methods.push({ Method: { name: fn.name.slice(prefix.length), mode, receiver: receiverType,
        parameters: parameters.map(parameter), result: slot(fn.result) } });
    }
    instances.push({ Instance: { name, methods } });
  }
  return instances;
}

export function derivedInterface(name: string, encodedWit: Uint8Array): PolicyResult {
  const wit = decodeWit(encodedWit);
  const pkg = wit.packages.find(({ name }) => name === "starstream:ledger");
  assert.ok(pkg?.interfaces.utxo !== undefined);
  const { parameter, slot } = typeDecoder(wit, new Map());
  const { functions } = wit.interfaces[pkg.interfaces.utxo];
  const methods = Object.values(functions).map((fn): PublicMethod => {
    assert.equal(fn.kind, "freestanding");
    return { Freestanding: { name: fn.name, parameters: fn.params.map(parameter), result: slot(fn.result) } };
  });
  return { Derived: { instances: [{ Instance: { name, methods } }] } };
}

export function unsupportedParameter(nativeError: string): PolicyResult {
  const match = /^parameter `([^`]+)` of method `([^`]+)` of UTXO instance `([^`]+)` has an unsupported type$/.exec(nativeError);
  assert.ok(match, "Expected the ledger's unsupported parameter error");
  const [, parameter, method, instance] = match;
  return { UnsupportedParameter: { instance, method, parameter } };
}
