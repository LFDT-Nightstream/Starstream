import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import type { Declaration, UtxoAbiMethodDeclaration } from "../../handoffs/interleave";

type CheckedParameter = { Parameter: { ty: string } };
type CheckedMethod = { Method: { name: string; parameters: CheckedParameter[]; result: string } };
type CheckedResource = {
  name: string;
  parts: ({ Constructor: { name: string; parameters: CheckedParameter[] } } |
    { AbiImplementation: { abi: Declaration; methods: CheckedMethod[] } })[];
};
type Definition = string | { Utxo: CheckedResource } | { Script: { name: string; parameters: unknown[]; result: string; body: unknown } };
type Module = { Module: { id: string; program: { Definitions: { definitions: Definition[] } }; imports: unknown } };
type CheckedGraph = { Modules: { entries: string[]; modules: Module[] } };

export type Companion = {
  source_sha256: string;
  artifact_sha256: string;
  entry_path: string;
  checked: CheckedGraph;
};
export type Member = { parameters: string[]; results: string[]; async: boolean };
export type Attestation = {
  source_digest: string;
  consumer_digest: string;
  provider_digest: string;
  import: { package: string; instance: string; external_id: string };
  consumer_members: Record<string, Member>;
  provider_members: Record<string, Member>;
};

function module(companion: Companion, source: string, artifact: string) {
  strictEqual(companion.source_sha256, source);
  strictEqual(companion.artifact_sha256, artifact);
  const { entries, modules } = companion.checked.Modules;
  deepStrictEqual(entries,[companion.entry_path]);
  strictEqual(modules.length,1);
  const [entry] = modules;
  strictEqual(entry.Module.id,companion.entry_path);
  return entry.Module;
}

const kebab = (name: string) => name.replace(/([a-z])([A-Z])/g, "$1-$2").replaceAll("_","-").toLowerCase();
function surface(module: Module["Module"], instance: string, provider: boolean) {
  const defs = module.program.Definitions.definitions;
  const resources = defs.filter((d): d is { Utxo: CheckedResource } => typeof d === "object" && "Utxo" in d &&
    kebab(d.Utxo.name) === instance);
  strictEqual(resources.length,1, "The checked module must contain the validated provider export");
  const [{ Utxo: resource }] = resources;
  const names = new Map<string, string>([[resource.name,"Utxo"]]);
  const owner = { Declared: { module: module.id, kind: "Utxo", name: resource.name } };
  const methods = new Map<string, UtxoAbiMethodDeclaration["UtxoAbiMethod"]>();
  const members: Record<string, Member> = {};
  const args = (params: CheckedParameter[]) => params.map(({ Parameter }) => {
    strictEqual(Parameter.ty,"U64");
    return "u64";
  });
  for (const part of resource.parts) {
    if ("Constructor" in part) {
      const { name, parameters } = part.Constructor;
      names.set(resource.name + "::" + name,"Constructor");
      members["[static]utxo." + kebab(name)] = {
        parameters: [...(provider ? ["own<utxo-context>"] : []), ...args(parameters)],
        results: ["own<utxo>"], async: false,
      };
    } else {
      ok("AbiImplementation" in part);
      const { abi, methods: implementation } = part.AbiImplementation;
      strictEqual(abi.Declared.module, module.id);
      strictEqual(abi.Declared.kind, "Abi");
      for (const { Method } of implementation) {
        const {name,parameters,result}=Method;
        names.set(resource.name + "::" + name, "Method");
        ok(!methods.has(name), "The checked Score surface requires distinct method names");
        methods.set(name, { owner, abi, name });
        ok(result === "U64" || result === "Unit");
        members["[method]utxo." + kebab(name)] = {
          parameters: ["borrow<utxo>", ...args(parameters)], results: result === "U64" ? ["u64"] : [], async: false,
        };
      }
    }
  }
  return { members, methods, names };
}

export function bindCompanions(attestation: Attestation, consumer: Companion, provider: Companion | undefined, exportName: string) {
  ok(provider, "missing-checked-provider");
  const caller = module(structuredClone(consumer),attestation.source_digest,attestation.consumer_digest);
  const callee = module(provider,attestation.source_digest,attestation.provider_digest);
  strictEqual(attestation.import.package,"starstream:utxo");
  const expected = surface(caller,attestation.import.instance,false);
  const supplied = surface(callee,attestation.import.instance,true);
  deepStrictEqual(expected.members,attestation.consumer_members, "checked consumer resource import signature mismatch");
  deepStrictEqual(supplied.members,attestation.provider_members, "checked provider resource export signature mismatch");
  deepStrictEqual(expected.names,supplied.names);

  const entries = caller.program.Definitions.definitions
    .filter((d): d is Extract<Definition,{Script:unknown}> => typeof d === "object" && "Script" in d && d.Script.name === exportName);
  strictEqual(entries.length,1);
  const [{ Script }] = entries;
  deepStrictEqual(Script.parameters,[]);
  strictEqual(Script.result,"Unit");
  const references = new Set<string>();
  function relink(term: unknown): unknown {
    if (Array.isArray(term)) return term.map(relink);
    if (!term || typeof term !== "object") return term;
    if ("UtxoAbiMethod" in term) {
      const method = term.UtxoAbiMethod as UtxoAbiMethodDeclaration["UtxoAbiMethod"];
      deepStrictEqual(method, expected.methods.get(method.name), "resource use outside the validated ABI");
      const rebound = supplied.methods.get(method.name);
      ok(rebound, "missing method on the checked provider");
      strictEqual(rebound.abi.Declared.name, method.abi.Declared.name);
      references.add(`${method.owner.Declared.name}::${method.name}`);
      return { UtxoAbiMethod: rebound };
    }
    if ("Declared" in term) {
      const { name, kind, module } = term.Declared as { name: string; kind: string; module: string };
      strictEqual(module,caller.id);
      strictEqual(kind,expected.names.get(name), "resource use outside the validated ABI");
      references.add(name);
      return { Declared: { name, kind, module: callee.id } };
    }
    return Object.fromEntries(Object.entries(term).map(([key,value]) => [key,relink(value)]));
  }
  Script.body = relink(Script.body);
  ok(references.size > 1, "No compiled external resource use bound in the entry");
  const checked: CheckedGraph = {
    Modules: { entries: [caller.id,callee.id], modules: [{ Module: caller }, { Module: callee }] },
  };
  return { checked, consumer: caller.id, provider: callee.id, instance: attestation.import.instance,
    provider_digest: attestation.provider_digest, references: [...references].sort() };
}
