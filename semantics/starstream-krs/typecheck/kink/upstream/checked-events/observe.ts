import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { eventIdentity, eventIdentityKey, type CheckedEvent, type EventDeclaration } from "../../../../typed-ast/event";
import { checkGraph } from "../../../run";

type Parameter = { Parameter: { name: string; slot: number; ty: string } };
type Argument = { Argument: { slot: number; ty: string } };
type Body = { Discard: {
  next: Body | { Tail: { value: string } };
  value: { Emit: {
    event: EventDeclaration;
    arguments: Argument[];
  } };
} };
type Definition = CheckedEvent<Parameter> |
  { Helper: { name: string; parameters: Parameter[]; body: Body } } |
  { Abi: { name: string } };
type ModuleGraph = { Modules: { entries: string[]; modules: {
  Module: { id: string; program: { Definitions: { definitions: Definition[] } } };
}[] } };

function checkedEventFacts(graph: ModuleGraph, entry: string) {
  deepStrictEqual(graph.Modules.entries, [entry]);
  strictEqual(graph.Modules.modules.length, 1);
  const [{ Module: { id, program: { Definitions: { definitions } } } }] = graph.Modules.modules;
  strictEqual(id, entry);
  const declarations = definitions.flatMap(definition => "Event" in definition ? [definition.Event] : []);
  const events = declarations.map(({ declaration, parameters }) => ({
    name: eventIdentity(declaration).name,
    parameters: parameters.map(({ Parameter: parameter }) => ({
      name: parameter.name,
      type: parameter.ty.toLowerCase(),
    })),
  }));
  const emissions = definitions.flatMap(definition => {
    if (!("Helper" in definition)) {
      ok("Event" in definition || "Abi" in definition, "Expected an ABI or event in the checked graph");
      return [];
    }
    const { name: helper, parameters, body } = definition.Helper;
    const calls = [];
    let cursor: Body | { Tail: { value: string } } = body;
    while ("Discard" in cursor) {
      const { value: { Emit: { event: target, arguments: args } }, next } = cursor.Discard;
      const event = eventIdentity(target);
      strictEqual(event.module, id);
      const key = eventIdentityKey(target);
      ok(declarations.some(({ declaration }) => eventIdentityKey(declaration) === key),
        "Event target does not bind to a checked declaration");
      const bindings = args.map(({ Argument: argument }) => {
        const parameter = parameters.find(({ Parameter }) => Parameter.slot === argument.slot);
        ok(parameter, "Event argument does not bind to a checked helper parameter");
        strictEqual(parameter.Parameter.ty, argument.ty);
        return { slot: argument.slot, type: argument.ty.toLowerCase() };
      });
      calls.push({ helper, event: event.name, arguments: bindings });
      cursor = next;
    }
    strictEqual(cursor.Tail.value, "Unit");
    return calls;
  });
  return { phase: "accepted", events, emissions };
}

const codes = new Map([
  ["unknown-event", "E0001"],
  ["call-argument-count", "E0030"],
  ["call-argument-type", "E0031"],
]);

const { protocol, inputs } = JSON.parse(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
strictEqual(protocol, "kink-implementation/6");
ok(/^[a-z_]+\.star$/.test(inputs.entry_path), "Expected an original upstream selector");
const selector = `typecheck::tests::${inputs.entry_path.slice(0, -".star".length)}`;
const source = Buffer.from(inputs.source.$hex, "hex");
const upstream = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../FLOW.toml")).text()) as {
  program: { id: string; text: string }[];
};
const original = upstream.program.find(({ id }) => id === selector);
ok(original, `Cannot find upstream selector ${selector}`);
deepStrictEqual(source, Buffer.from(original.text), "Expected the exact upstream source bytes");

function nativeObservation() {
  const oracle = join(import.meta.dir, ".native-oracle");
  const result = Bun.spawnSync([oracle], { stdin: source });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return JSON.parse(result.stdout.toString());
}

async function krsObservation() {
  const graph = await loadFixtureGraph({
    ...inputs,
    workspace: false,
    fixture_paths: [],
    fixture_sources: [],
  });
  const outcome = checkGraph(graph);
  if (outcome.class === "finished") {
    deepStrictEqual(outcome.cells.module_diagnostics, []);
    return checkedEventFacts(outcome.cells.typed_module_graph as ModuleGraph, inputs.entry_path);
  }
  strictEqual(outcome.class, "refused");
  deepStrictEqual(outcome.cells.module_diagnostics, [
    { Body: { module: inputs.entry_path, reason: outcome.reason } },
  ]);
  const code = codes.get(outcome.reason ?? "");
  ok(code, `Unexpected checker refusal ${outcome.reason}`);
  return { phase: "type-rejected", codes: [code] };
}

const observation = Bun.argv[2] === "--native" ? nativeObservation() : await krsObservation();
const diagnostic = JSON.stringify(observation, (_key, value) => {
  if (value === null || typeof value !== "object" || Array.isArray(value)) return value;
  return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
