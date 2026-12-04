import assert from "node:assert/strict";

export type Kind = "utxo" | "token";
export type ResourceMembership = Record<string, Kind>;
type Ref = number | string;
type Site = { owner: string; name: string };
type Carrier = { borrow: Site } | { own: Site } | { record: Site };
type Parameter = readonly [string, Carrier];
type Signature = { parameters: Parameter[]; result: Carrier };
type Function = { kind: string | object; name: string; params: { name: string; type: Ref }[]; result?: Ref };
type Interface = { name: string | null; package: number; types: Record<string, number>; functions: Record<string, Function> };
type Type = {
  name: string | null; owner: { interface?: number; world?: number } | null;
  kind: string | { type: Ref } | { record: unknown } | { handle: { borrow: number } | { own: number } };
};
type Item = { interface?: { id: number }; type?: number };
export type Resolve = {
  worlds: { name: string; package: number; imports: Record<string, Item>; exports: Record<string, Item> }[];
  interfaces: Interface[];
  packages: { name: string; interfaces: Record<string, number>; worlds: Record<string, number> }[];
  types: Type[];
};

type Adapter = {
  kind: Kind;
  getStorage: Signature;
  setStorage: Signature;
  upcast: Signature | null;
  downcast: boolean;
};
export type Adapters = Record<string, Adapter>;

const builtin = "starstream:std/builtin";
const context = "starstream:std/utxo-context";
const local = (name: string) => `starstream:self/${name}`;
const exported = (name: string) => `root:component/root/export/${name}`;
const site = (owner: string, name: string) => ({ owner, name });

export function documentedContracts(pinned: Adapters): Adapters {
  return Object.fromEntries(Object.entries(pinned).map(([name, { kind, upcast, downcast }]) => {
    const resource = site(exported(name), kind);
    const storage = { record: site(exported(name), "storage") };
    const restore: Parameter[] = [];
    if (kind === "utxo") restore.push(["ctx", { own: site(context, "utxo-context") }]);
    restore.push(["storage", storage]);
    return [name, {
      kind,
      getStorage: { parameters: [["self", { borrow: resource }]], result: storage },
      setStorage: { parameters: restore, result: { own: resource } },
      upcast: upcast ? { parameters: [["self", { borrow: site(local(name), kind) }]], result: { own: site(builtin, kind) } } : null,
      downcast,
    }];
  }));
}

export function membership(adapters: Adapters): ResourceMembership {
  return Object.fromEntries(Object.entries(adapters).map(([name, { kind }]) => [name, kind]));
}

export function selectedAdapters(wit: Resolve, world: number): Adapters {
  const selected = wit.worlds[world];
  assert.ok(selected);
  const selectedPackage = wit.packages[selected.package];
  assert.equal(selected.name, "root");
  assert.equal(selectedPackage?.name, "root:component");
  assert.equal(selectedPackage.worlds[selected.name], world);

  const exportOwners = new Map(Object.entries(selected.exports).flatMap(([name, item]) =>
    item.interface ? [[item.interface.id, name] as const] : []));
  const importIds = new Set(Object.values(selected.imports).flatMap(item => item.interface ? [item.interface.id] : []));
  function interfaceOwner(id: number) {
    const iface = wit.interfaces[id];
    assert.ok(iface, id);
    const pkg = wit.packages[iface.package];
    assert.ok(pkg, id);
    if (iface.name !== null) {
      assert.equal(pkg.interfaces[iface.name], id);
      assert.ok(importIds.has(id), iface.name);
      return `${pkg.name}/${iface.name}`;
    }
    assert.equal(iface.package, selected.package);
    const name = exportOwners.get(id);
    assert.ok(name, id);
    return exported(name);
  }

  function concrete(ref: Ref): [number, Type] {
    assert.equal(typeof ref, "number", String(ref));
    const id = ref as number;
    const term = wit.types[id];
    assert.ok(term, id);
    return typeof term.kind === "object" && "type" in term.kind ? concrete(term.kind.type) : [id, term];
  }

  function nominal(ref: Ref, kind: "resource" | "record") {
    const [id, term] = concrete(ref);
    const owner = term.owner?.interface;
    assert.ok(term.name && owner !== undefined, id);
    assert.equal(wit.interfaces[owner]?.types[term.name], id);
    if (kind === "resource") assert.equal(term.kind, "resource");
    else assert.ok(typeof term.kind === "object" && "record" in term.kind, term.name);
    return site(interfaceOwner(owner), term.name);
  }

  function carrier(ref: Ref): Carrier {
    const [id, { kind }] = concrete(ref);
    if (kind === "resource") return { own: nominal(id, "resource") };
    if (typeof kind === "object" && "record" in kind) return { record: nominal(id, "record") };
    assert.ok(typeof kind === "object" && "handle" in kind, id);
    const { handle } = kind;
    return "borrow" in handle ? { borrow: nominal(handle.borrow, "resource") } : { own: nominal(handle.own, "resource") };
  }

  function resource(id: number): Kind | undefined {
    const iface = wit.interfaces[id];
    assert.ok(iface, id);
    const resources = Object.entries(iface.types).flatMap(([name, ref]): Kind[] => {
      const term = wit.types[ref];
      assert.ok(term, ref);
      if (term.kind !== "resource" || term.owner?.interface !== id) return [];
      assert.equal(term.name, name);
      assert.ok(name === "utxo" || name === "token", name);
      return [name];
    });
    assert.ok(resources.length <= 1, id);
    return resources[0];
  }

  function signature(iface: Interface, name: string): Signature {
    const fn = iface.functions[name];
    assert.ok(fn, name);
    assert.equal(fn.name, name);
    assert.equal(fn.kind, "freestanding");
    assert.ok(fn.result !== undefined, name);
    return { parameters: fn.params.map(({ name, type }) => [name, carrier(type)]), result: carrier(fn.result) };
  }

  const selfImports = new Map<string, { id: number; kind: Kind }>();
  for (const id of importIds) {
    const iface = wit.interfaces[id]!;
    if (wit.packages[iface.package]?.name !== "starstream:self") continue;
    assert.ok(iface.name);
    assert.equal(interfaceOwner(id), local(iface.name));
    const kind = resource(id);
    assert.ok(kind, iface.name);
    assert.ok(!selfImports.has(iface.name), iface.name);
    selfImports.set(iface.name, { id, kind });
  }
  const result: Adapters = {};
  for (const [id, name] of exportOwners) {
    const kind = resource(id);
    if (!kind) continue;
    assert.equal(interfaceOwner(id), exported(name));
    const pair = selfImports.get(name);
    assert.ok(pair, name);
    assert.equal(pair.kind, kind);
    assert.notEqual(pair.id, id);
    const exportIface = wit.interfaces[id]!;
    const importIface = wit.interfaces[pair.id]!;
    assert.ok(!("get-storage" in importIface.functions || "set-storage" in importIface.functions), name);
    assert.ok(!("upcast" in exportIface.functions || "downcast" in exportIface.functions), name);
    assert.ok(!Object.hasOwn(result, name), name);
    result[name] = {
      kind,
      getStorage: signature(exportIface, "get-storage"),
      setStorage: signature(exportIface, "set-storage"),
      upcast: "upcast" in importIface.functions ? signature(importIface, "upcast") : null,
      downcast: "downcast" in importIface.functions,
    };
  }
  assert.deepEqual(Object.keys(result).sort(), [...selfImports.keys()].sort());
  return result;
}
