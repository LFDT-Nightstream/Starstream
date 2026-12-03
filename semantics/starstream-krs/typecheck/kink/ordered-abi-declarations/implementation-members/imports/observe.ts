import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import type { WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { canonicalJSON } from "../../../../diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { ledgerRuntimeBindings } from "../../../../../../starstream-ledger-krs/wit-bindings";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type ValueType = string | { Abi: { declaration: Declaration } } | { Record: { fields: { Named: Field }[] } };
type Field = { name: string; ty: ValueType };
type Parameter = { Value: Field } | { Parameter: Field };
type ResourceMethod = { name: string; parameters: Parameter[]; result: ValueType };
type AbiBody = { AbiImplementation: { abi: Declaration; methods: { Method: ResourceMethod }[] } };
type Definition = string | { Utxo: { name: string; parts: (AbiBody | Record<string, unknown>)[] } } | Record<string, unknown>;
type SourceModule = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { modules: ({ Module: SourceModule } | { Linked: SourceModule })[] } };
type Shape = string | { abi: { module: string; name: string } } | { record: [string, Shape][] };
type MethodFacts = { module: string; utxo: string; abi: string; method: string; parameters: [string, Shape][]; result: Shape };
type Accepted = { outcome: "accepted"; methods: MethodFacts[] };
type Rejected = { outcome: "rejected"; diagnostics: { module: string; code: string }[] };
const root = resolve(import.meta.dir, "../../../../..");

function shape(ty: ValueType): Shape {
  if (typeof ty === "string" && /^(?:Unit|Bool|[IU](?:8|16|32|64))$/.test(ty)) return ty.toLowerCase();
  if (typeof ty === "object" && "Abi" in ty) {
    const { module, name, kind } = ty.Abi.declaration.Declared;
    strictEqual(kind, "Abi");
    return { abi: { module, name } };
  }
  if (typeof ty === "object" && "Record" in ty) {
    return { record: ty.Record.fields.map(({ Named }) => [Named.name, shape(Named.ty)]) };
  }
  throw Error("Type is outside the implementation signature projection: " + JSON.stringify(ty));
}

function methodFacts(artifact: Graph): MethodFacts[] {
  const methods: MethodFacts[] = [];
  for (const node of artifact.Modules.modules) {
    const module = "Module" in node ? node.Module : node.Linked;
    for (const definition of module.program.Definitions.definitions) {
      if (typeof definition !== "object" || !("Utxo" in definition)) continue;
      const utxo = definition.Utxo as { name: string; parts: (AbiBody | Record<string, unknown>)[] };
      for (const part of utxo.parts) {
        if (!("AbiImplementation" in part)) continue;
        const { abi, methods: members } = (part as AbiBody).AbiImplementation;
        for (const { Method: method } of members) {
          strictEqual(abi.Declared.kind, "Abi");
          methods.push({ module: module.id, utxo: utxo.name, abi: abi.Declared.name, method: method.name,
            parameters: method.parameters.map(formal => {
              const { name, ty } = "Value" in formal ? formal.Value : formal.Parameter;
              return [name, shape(ty)];
            }), result: shape(method.result) });
        }
      }
    }
  }
  return methods;
}

function native(directory: string): Accepted | Rejected {
  const oracle = Bun.env.STARSTREAM_NOMINAL_IMPLEMENTATION_ORACLE ?? join(import.meta.dir, ".native-oracle");
  const run = Bun.spawnSync([oracle, directory]);
  if (run.exitCode !== 0) throw Error(run.stderr.toString());
  const { observation } = JSON.parse(run.stdout.toString()) as { observation: Accepted | Rejected | { outcome: "unavailable"; reason: string } };
  if (observation.outcome === "unavailable") throw Error(observation.reason);
  return observation;
}

async function krs(directory: string): Promise<Accepted | Rejected> {
  const checker = Bun.env.STARSTREAM_CHECKER_MODEL ?? root;
  const syntax = Bun.env.STARSTREAM_SOURCE_MODEL ?? root;
  const { loadWorkspaceGraph }: typeof import("../../../../../syntax/module-graph") = await import(join(syntax, "syntax/module-graph.ts"));
  const { checkGraph }: typeof import("../../../../run") = await import(join(checker, "typecheck/run.ts"));
  const catalog = { $map: Object.entries(ledgerRuntimeBindings()).map(([name, signature]) => [
    name, "Type" in signature ? {
      $ctor: { "starstream_typed_ast::host::Signature::Type": [
        signature.Type.interface, signature.Type.name, signature.Type.ty,
      ] },
    } : signature,
  ]) };
  const result = checkGraph(loadWorkspaceGraph(directory), catalog);
  const artifact = result.cells.typed_module_graph as Graph;
  if (result.class === "finished") {
    strictEqual(result.cells.outcome, "completed");
    deepStrictEqual(result.cells.module_diagnostics, []);
    return { outcome: "accepted", methods: methodFacts(artifact) };
  }
  strictEqual(result.class, "refused");
  strictEqual(result.cells.outcome, "rejected");
  deepStrictEqual(artifact, { Modules: { entries: [], modules: [] } });
  const body = result.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  ok(body.length);
  strictEqual(result.reason, body[0].Body.reason);
  const codes: Record<string, string> = {
    "call-argument-type": "E0031", "return-mismatch": "E0009",
    "unknown-parameter-type": "E0011", "unknown-namespace": "E0017",
  };
  return { outcome: "rejected", diagnostics: body.map(({ Body: { module, reason } }) => {
    const code = codes[reason];
    ok(code, "Unexpected implementation diagnostic " + reason);
    return { module, code };
  }) };
}

async function observe(request: { protocol: string; inputs: WorkspaceFixture }, side: string) {
  const { protocol, inputs } = request;
  const { entry_path, source, workspace, fixture_paths, fixture_sources } = inputs;
  strictEqual(protocol, "kink-implementation/6");
  strictEqual(workspace, true);
  strictEqual(fixture_paths.length, fixture_sources.length);
  const paths = [entry_path, ...fixture_paths];
  const sources = [source, ...fixture_sources];
  strictEqual(new Set(paths).size, paths.length);
  const directory = await mkdtemp(join(tmpdir(), "starstream-nominal-implementation-"));
  try {
    for (const [index, path] of paths.entries()) {
      if (path.includes("\\") || path.split("/").some(part => part === "" || part === "." || part === "..")) throw Error("Invalid fixture path " + path);
      const file = join(directory, path);
      await mkdir(dirname(file), { recursive: true });
      await Bun.write(file, Buffer.from(sources[index].$hex, "hex"));
    }
    if (side === "native") return native(directory);
    if (side === "krs") return await krs(directory);
    throw Error("Expected the native or krs observer");
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

try {
  const observation = await observe(JSON.parse(await Bun.stdin.text()), Bun.argv[2]);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(observation) }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
