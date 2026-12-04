import assert from "node:assert/strict";

export const builtin = "starstream:std/builtin";
export const context = "starstream:std/utxo-context";
export const standardOwners = [builtin, context] as const;
type Owner = typeof standardOwners[number];
type Ref = number | string;
type Carrier = string | { resource: string } | { borrow: string } | { own: string } | { tuple: Carrier[] };
type TypeKind = "resource" | { tuple: { types: Ref[] } } | { handle: { borrow: number } | { own: number } } | { type: Ref };
type Func = { name: string; kind: "freestanding" | { method: number }; params: { name: string; type: Ref }[]; result?: Ref };
export type Resolve = {
  packages: { name: string; interfaces: Record<string, number>; worlds: Record<string, number> }[];
  interfaces: { name: string | null; package: number; types: Record<string, number>; functions: Record<string, Func> }[];
  types: { name: string | null; owner: { interface?: number; world?: number } | null; kind: TypeKind }[];
  worlds: { name: string; package: number; imports: Record<string, { type?: number; interface?: { id: number } }> }[];
};

function qualify(wit: Resolve, id: number) {
  const iface = wit.interfaces[id];
  assert.ok(iface?.name);
  const pkg = wit.packages[iface.package];
  assert.ok(pkg);
  assert.equal(pkg.interfaces[iface.name], id);
  return `${pkg.name}/${iface.name}`;
}

function nominal(wit: Resolve, id: number) {
  const type = wit.types[id];
  assert.ok(type?.name);
  assert.equal(type.kind, "resource");
  const owner = type.owner?.interface;
  assert.ok(owner !== undefined, type.name);
  assert.equal(wit.interfaces[owner]?.types[type.name], id);
  return `${qualify(wit, owner)}::${type.name}`;
}

function carrier(wit: Resolve, ref: Ref): Carrier {
  if (typeof ref === "string") return ref;
  const type = wit.types[ref];
  assert.ok(type, ref);
  const { kind } = type;
  if (kind === "resource") return { resource: nominal(wit, ref) };
  if ("type" in kind) return carrier(wit, kind.type);
  if ("tuple" in kind) return { tuple: kind.tuple.types.map(item => carrier(wit, item)) };
  const { handle } = kind;
  return "borrow" in handle ? { borrow: nominal(wit, handle.borrow) } : { own: nominal(wit, handle.own) };
}

function shape(wit: Resolve, id: number) {
  const owner = qualify(wit, id);
  const iface = wit.interfaces[id]!;
  const resources = Object.entries(iface.types).map(([name, resource]) => {
    const qualified = nominal(wit, resource);
    assert.equal(qualified, `${owner}::${name}`);
    return qualified;
  }).sort();
  const members = Object.fromEntries(Object.entries(iface.functions).map(([name, fn]) => {
    assert.equal(fn.name, name);
    const parameters = fn.params.map(({ name, type }) => [name, carrier(wit, type)] as const);
    const receiver = fn.kind === "freestanding" ? null : nominal(wit, fn.kind.method);
    if (receiver !== null) {
      assert.ok(resources.includes(receiver), name);
      assert.deepEqual(parameters[0], ["self", { borrow: receiver }]);
    }
    return [name, { receiver, parameters, results: fn.result === undefined ? [] : [carrier(wit, fn.result)] }];
  }));
  return { resources, members };
}

export function declaredInterface(wit: Resolve, owner: Owner) {
  const [packageName, name] = owner.split("/") as [string, string];
  const id = wit.packages.find(pkg => pkg.name === packageName)?.interfaces[name];
  assert.ok(id !== undefined, owner);
  assert.equal(qualify(wit, id), owner);
  return shape(wit, id);
}

export function selectedInterfaces(wit: Resolve, world: number) {
  const selected = wit.worlds[world];
  assert.ok(selected);
  assert.equal(selected.name, "root");
  assert.equal(wit.packages[selected.package]?.worlds[selected.name], world);
  const observed: Record<string, ReturnType<typeof shape>> = {};
  for (const item of Object.values(selected.imports)) {
    if (!item.interface) continue;
    const id = item.interface.id;
    const owner = qualify(wit, id);
    if (!standardOwners.some(standard => standard === owner)) continue;
    assert.ok(!Object.hasOwn(observed, owner), owner);
    observed[owner] = shape(wit, id);
  }
  return observed;
}
