import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type Target = { Local: { declaration: Declaration } } | { Coordinator: { declaration: Declaration } };
type Import = {
  Binding: { local: string; target: Target; parameters: string[]; result: string; capabilities: string[] };
};
type Integer = { Integer: { ty: string; value: number } };
type Reference = { Argument: { ty: string; slot: number } };
type Call = { Call: { callee: Target; result: string; arguments: Expression[] } };
type Binary = { Binary: { op: string; ty: string; left: Expression; right: Expression } };
type Expression = Integer | Reference | Call | Binary;
type Script = {
  name: string;
  parameters: ({ Parameter: { name: string } } | { Resource: { name: string } })[];
  body: { Let?: { name: string; value: Expression } };
};
type Program = { Definitions: { definitions: (string | { Script?: Script })[] } };
type Module = { Module: { id: string; program: Program } } |
  { Linked: { id: string; program: Program; bindings: Import[] } };
type Graph = { Modules: { modules: Module[]; entries: string[] } };

function target(callee: Target) {
  if ("Local" in callee) return { ...callee.Local.declaration.Declared, kind: "helper" };
  if ("Coordinator" in callee) return { ...callee.Coordinator.declaration.Declared, kind: "coordinator" };
  throw new Error("Expected a linked helper or coordinator");
}

function typeName(ty: string) {
  return ty === "Unit" ? "()" : ty.toLowerCase();
}

function expression(input: Expression, parameters: Script["parameters"]): object {
  if ("Binary" in input) {
    const { op, ty, left, right } = input.Binary;
    if (op !== "Add") throw new Error("Unexpected binary operator " + op);
    return {
      Binary: { op: "+", ty: typeName(ty), left: expression(left, parameters), right: expression(right, parameters) },
    };
  }
  if ("Call" in input) {
    const { arguments: args, callee, result } = input.Call;
    return { Call: { ...target(callee), ty: typeName(result), arguments: args.map((arg) => expression(arg, parameters)) } };
  }
  if ("Argument" in input) {
    const { slot, ty } = input.Argument;
    const param = parameters[slot];
    if (!param) throw new Error("Unexpected argument slot " + slot);
    const { name } = "Parameter" in param ? param.Parameter : param.Resource;
    return { Reference: { name, ty: typeName(ty) } };
  }
  if ("Integer" in input) {
    const { value, ty } = input.Integer;
    return { Integer: { value, ty: typeName(ty) } };
  }
  throw new Error("Unexpected checked initializer " + JSON.stringify(input));
}

function accepted(artifact: Graph, entry: string) {
  const { modules, entries } = artifact.Modules;
  const links = modules.flatMap((mod) => {
    if (!("Linked" in mod)) return [];
    return mod.Linked.bindings.map(({ Binding: binding }) => {
      const source = target(binding.target);
      return { Link: {
        importer: mod.Linked.id, local: binding.local, module: source.module, kind: source.kind, name: source.name,
        parameters: binding.parameters.map(typeName), result: typeName(binding.result), capabilities: binding.capabilities,
      } };
    });
  });
  const definitions = modules
    .map((mod) => "Linked" in mod ? mod.Linked : mod.Module)
    .find((mod) => mod.id === entry)?.program.Definitions.definitions;
  const script = definitions?.flatMap((def) => typeof def === "string" || !def.Script ? [] : [def.Script])
    .find((def) => def.name === "run");
  if (!script || script.body.Let?.name !== "first") throw new Error("Missing the first initializer in run");
  return {
    outcome: "accepted", diagnostics: [], entries: entries.toSorted(), links,
    initializer: expression(script.body.Let.value, script.parameters),
  };
}

try {
  const raw = await Bun.stdin.text();
  const request = JSON.parse(raw) as { protocol: string; inputs: WorkspaceFixture };
  if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
  if (Bun.argv[2] === "--native") {
    const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
    const result = Bun.spawnSync([oracle, "--checked-linking"], {
      stdin: Buffer.from(raw), stdout: "pipe", stderr: "pipe",
    });
    if (result.exitCode !== 0) throw new Error(result.stderr.toString());
    console.log(result.stdout.toString().trim());
    process.exit(0);
  }
  const graph = await loadFixtureGraph(request.inputs);
  const end = checkGraph(graph);
  let cells;
  if (end.class === "finished" && end.cells.outcome === "completed") {
    cells = accepted(end.cells.typed_module_graph as Graph, request.inputs.entry_path);
  } else if (end.class === "refused" && end.cells.outcome === "rejected") {
    const diagnostic = end.reason === "call-argument-type" ? "E0031" : end.reason ?? "unclassified";
    cells = { outcome: "type-rejected", diagnostics: [diagnostic], entries: [], links: [], initializer: "Absent" };
  } else {
    throw new Error("Checker could not supply the handoff: " + JSON.stringify(end));
  }
  console.log(JSON.stringify({ end: "final", cells, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
