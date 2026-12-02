import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import type { WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { canonicalJSON } from "../../../../diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { ledgerRuntimeBindings } from "../../../../../../starstream-ledger-krs/wit-bindings";

type Identity = { module: string; name: string };
type Declaration = { Declared: Identity & { kind: string } };
type Body = { Yield: { abis: Declaration[]; next: Body } } | { Tail: { value: unknown } };
type Part = { Constructor: { name: string; body: Body } }
  | { AbiImplementation: { abi: Declaration; method_order: string[]; methods: { Method: { name: string } }[] } }
  | { PublicMethod: unknown } | { PrivateMethod: unknown };
type Definition = string | Record<string, unknown>;
type CheckedModule = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };
type Constructor = { module: string; utxo: string; name: string; yields: Identity[][] };
type Implementation = { module: string; utxo: string; abi: Identity; method_order: string[]; methods: string[] };
type Accepted = { outcome: "accepted"; constructors: Constructor[]; implementations: Implementation[] };
type Rejected = { outcome: "rejected"; diagnostics: { module: string; code: string }[] };
const root = resolve(import.meta.dir, "../../../../..");

function identity(declaration: Declaration): Identity {
  const { module, kind, name } = declaration.Declared;
  strictEqual(kind, "Abi");
  return { module, name };
}

function yieldsOf(body: Body): Identity[][] {
  const yields: Identity[][] = [];
  while ("Yield" in body) {
    yields.push(body.Yield.abis.map(identity));
    body = body.Yield.next;
  }
  ok("Tail" in body, "Expected a straight-line checked yield constructor");
  strictEqual(body.Tail.value, "Unit");
  return yields;
}

function accepted(artifact: Graph): Accepted {
  const constructors: Constructor[] = [];
  const implementations: Implementation[] = [];
  for (const node of artifact.Modules.modules) {
    const module = "Module" in node ? node.Module : node.Linked;
    for (const definition of module.program.Definitions.definitions) {
      if (typeof definition !== "object" || !("Utxo" in definition)) continue;
      const utxo = definition.Utxo as { name: string; parts: Part[] };
      for (const part of utxo.parts) {
        if ("Constructor" in part) {
          const { name, body } = part.Constructor;
          constructors.push({ module: module.id, utxo: utxo.name, name, yields: yieldsOf(body) });
        } else if ("AbiImplementation" in part) {
          const { abi, methods, method_order } = part.AbiImplementation;
          implementations.push({ module: module.id, utxo: utxo.name, abi: identity(abi), method_order,
            methods: methods.map(({ Method }) => Method.name) });
        }
      }
    }
  }
  return { outcome: "accepted", constructors, implementations };
}

function native(directory: string): Accepted | Rejected {
  const oracle = Bun.env.STARSTREAM_ABI_YIELD_ORACLE ?? join(import.meta.dir, ".native-oracle");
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
    return accepted(artifact);
  }
  strictEqual(result.class, "refused");
  strictEqual(result.cells.outcome, "rejected");
  deepStrictEqual(artifact, { Modules: { entries: [], modules: [] } });
  const body = result.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  ok(body.length);
  strictEqual(result.reason, body[0].Body.reason);
  const codes: Record<string, string> = { "unknown-parameter-type": "E0011", "unavailable-yield-abi": "E0047" };
  return { outcome: "rejected", diagnostics: body.map(({ Body: { module, reason } }) => {
    const code = codes[reason];
    ok(code, "Unexpected exposure diagnostic " + reason);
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
  const directory = await mkdtemp(join(tmpdir(), "starstream-abi-exposure-"));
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
