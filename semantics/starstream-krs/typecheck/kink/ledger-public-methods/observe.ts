import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { parseSource } from "../../../syntax/run";
import { checkAst } from "../../run";

const expectedHash = new Map([
  ["rpc_get_utxo_wit.star", "11cd1c25bff323ca31c0182d36015f4428e71e9d5d6981631f13da03ed71b73b"],
  ["publish_unsupported_utxo_method.star", "810ec19f25c68cd290cc2aeb4c91c4ae96330faf8ded37efd3d8f7af1d586a90"],
]);

type Shared = string | { tuple: Shared[] } | { option: Shared } | { result: { ok: Shared; err: Shared } };
type Signature = { name: string; parameters: { name: string; type: Shared }[]; result: Shared };
type CheckedType = string | { Tuple: { members: CheckedMembers } } | { Enum: { representation: "Option" | "Result" | "Variant"; variants: { Case: { name: string; payload: CheckedType } }[] } };
type CheckedMembers = "End" | { More: { head: CheckedType; rest: CheckedMembers } };
type CheckedParameter = { name: string; ty: CheckedType; slot: number };
type CheckedMethod = { name: string; parameters: ({ Value: CheckedParameter } | { Parameter: CheckedParameter })[]; result: CheckedType };
type CheckedUtxo = { Utxo: { name: string; parts: { PublicMethod?: { method: { Method: CheckedMethod } } }[] } };
type CheckedProgram = { Definitions: { definitions: CheckedUtxo[] } };
type Inputs = { source: { $hex: string }; entry_path: string; fixture_paths: []; fixture_sources: []; workspace: false };
type WitRef = number | string;
type WitKind = string | { tuple: { types: WitRef[] } } | { option: WitRef } | { result: { ok: WitRef; err: WitRef } } | { handle: { borrow?: number } } | { type: number };
type Wit = {
  worlds: { name: string; exports: Record<string, { interface: { id: number } }> }[];
  interfaces: { name: string | null; package: number | null; types: Record<string, number>; functions: Record<string, {
    name: string; kind: string | { method?: number }; params: { name: string; type: WitRef }[]; result?: WitRef;
  }> }[];
  types: { name: string | null; owner: { interface: number } | null; kind: WitKind }[];
  packages: { name: string }[];
};

const primitives = new Map([["I64", "s64"], ["U8", "u8"], ["Bool", "bool"], ["Unit", "unit"], ["AnyUtxo", "any-utxo"]]);
function checkedType(type: CheckedType): Shared {
  if (typeof type === "string") {
    const mapped = primitives.get(type);
    assert.ok(mapped, `Unknown checked primitive ${type}`);
    return mapped;
  }
  if ("Tuple" in type) {
    const elements: Shared[] = [];
    for (let node = type.Tuple.members; node !== "End"; node = node.More.rest) elements.push(checkedType(node.More.head));
    return { tuple: elements };
  }
  const variants = new Map(type.Enum.variants.map(({ Case }) => [Case.name, checkedType(Case.payload)]));
  assert.equal(variants.size, 2);
  const payload = (name: string): Shared => {
    const type = variants.get(name);
    assert.ok(type && typeof type !== "string" && "tuple" in type);
    assert.equal(type.tuple.length, 1);
    return type.tuple[0];
  };
  if (type.Enum.representation === "Option") {
    assert.equal(variants.get("None"), "unit");
    return { option: payload("Some") };
  }
  assert.equal(type.Enum.representation, "Result", "Expected a builtin sum in the public method signature");
  return { result: { ok: payload("Ok"), err: payload("Err") } };
}

function witType(ref: WitRef, wit: Wit): Shared {
  if (typeof ref === "string") {
    assert.ok(["s64", "u8", "bool"].includes(ref));
    return ref;
  }
  const { kind } = wit.types[ref];
  assert.equal(typeof kind, "object");
  if (typeof kind === "string") throw new Error(`Unknown WIT type ${kind}`);
  if ("tuple" in kind) return { tuple: kind.tuple.types.map((ref) => witType(ref, wit)) };
  if ("option" in kind) return { option: witType(kind.option, wit) };
  if ("result" in kind) return { result: { ok: witType(kind.result.ok, wit), err: witType(kind.result.err, wit) } };
  assert.ok("handle" in kind && kind.handle.borrow !== undefined, "Expected a borrowed builtin handle");
  let resource = wit.types[kind.handle.borrow];
  while (typeof resource.kind === "object" && "type" in resource.kind) resource = wit.types[resource.kind.type];
  assert.equal(resource.kind, "resource");
  assert.equal(resource.name, "utxo");
  assert.ok(resource.owner);
  const iface = wit.interfaces[resource.owner.interface];
  assert.equal(iface.name, "builtin");
  assert.notEqual(iface.package, null);
  assert.equal(wit.packages[iface.package!].name, "starstream:std");
  return "any-utxo";
}

const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
assert.deepEqual(inputs.fixture_paths, []);
assert.deepEqual(inputs.fixture_sources, []);
assert.equal(inputs.workspace, false);
const bytes = Buffer.from(inputs.source.$hex, "hex");
const sourceHash = new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
assert.equal(sourceHash, expectedHash.get(inputs.entry_path));

const directory = await mkdtemp(join(tmpdir(), "starstream-ledger-abi-observation."));
let methods: Signature[];
try {
  const path = join(directory, inputs.entry_path);
  await Bun.write(path, bytes);
  if (Bun.argv[2] === "checked") {
    const checked = checkAst(parseSource(path));
    assert.equal(checked.class, "finished", checked.reason);
    const { Definitions } = checked.cells.typed_program as CheckedProgram;
    assert.equal(Definitions.definitions.length, 1);
    const [{ Utxo }] = Definitions.definitions;
    assert.equal(Utxo.name, "Counter");
    methods = Utxo.parts.flatMap(({ PublicMethod }) => {
      if (!PublicMethod) return [];
      const { name, parameters, result } = PublicMethod.method.Method;
      return [{ name, parameters: parameters.map((parameter, slot) => {
        const value = "Value" in parameter ? parameter.Value : parameter.Parameter;
        assert.equal(value.slot, slot);
        return { name: value.name, type: checkedType(value.ty) };
      }), result: checkedType(result) }];
    });
  } else {
    assert.equal(Bun.argv[2], "pinned-component");
    const binary = Bun.env.STARSTREAM_PINNED_COMPONENT_ORACLE ?? join(import.meta.dir, "pinned-compile");
    const observed = Bun.spawnSync([binary, path]);
    assert.equal(observed.exitCode, 0, observed.stderr.toString());
    const decoded = Bun.spawnSync([Bun.env.WASM_TOOLS ?? "wasm-tools", "component", "wit", "--json"], { stdin: observed.stdout });
    assert.equal(decoded.exitCode, 0, decoded.stderr.toString());
    const wit = JSON.parse(decoded.stdout.toString()) as Wit;
    const world = wit.worlds.find(({ name }) => name === "root");
    assert.ok(world?.exports.counter);
    const iface = wit.interfaces[world.exports.counter.interface.id];
    const resource = iface.types.utxo;
    assert.equal(wit.types[resource].kind, "resource");
    const prefix = "[method]utxo.";
    methods = Object.values(iface.functions).flatMap((fn) => {
      if (typeof fn.kind !== "object" || fn.kind.method !== resource) return [];
      assert.ok(fn.name.startsWith(prefix));
      const [self, ...parameters] = fn.params;
      assert.equal(self.name, "self");
      assert.equal(typeof self.type, "number");
      assert.deepEqual(wit.types[self.type as number].kind, { handle: { borrow: resource } });
      return [{ name: fn.name.slice(prefix.length), parameters: parameters.map(({ name, type }) => ({ name, type: witType(type, wit) })),
        result: fn.result === undefined ? "unit" : witType(fn.result, wit) }];
    });
  }
} finally {
  await rm(directory, { recursive: true, force: true });
}
assert.ok(methods.length);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify({ source_sha256: sourceHash, resource: "counter", methods }) }, readings: [] }));
