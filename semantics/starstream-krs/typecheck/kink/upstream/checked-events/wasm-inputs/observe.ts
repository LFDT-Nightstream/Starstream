import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import type { CheckedEvent, EventDeclaration } from "../../../../../typed-ast/event";

const workspace = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(Bun.env.STARSTREAM_REPO ?? join(workspace, "../.."));
const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const entries = new Set(["events.star", "utxo_main_fn.star", "utxo_fn.star"]);

type Parameter = { Parameter: { name: string; slot: number; ty: string } };
type Argument = { Integer: { value: number; ty: string } };
type Declared = { Declared: { kind: string; module: string; name: string } };
type Private = { UtxoHelper: { index: number; owner: Declared } };
type Operation = { Emit: { event: EventDeclaration; arguments: Argument[] } } |
  { Call: { callee: { Local: { declaration: Declared | Private } }; arguments: Argument[]; result: string } };
type Body = { Discard: { next: Body; value: Operation } } | { Tail: { value: string } };
type Routine = { name: string; parameters: Parameter[]; body: Body };
type Member = { Constructor: Routine } | { PrivateMethod: { declaration: Private; method: { Method: Routine } } };
type Definition = CheckedEvent<Parameter> | { Abi: unknown } | { Script: Routine } |
  { Test: { body: Body; description: { Named: { value: string } } } } |
  { Utxo: { name: string; parts: Member[] } };
type Graph = { Modules: { entries: string[]; modules: {
  Module: { id: string; program: { Definitions: { definitions: Definition[] } } };
}[] } };
type RoutineIdentity = { kind: "script" | "test" | "utxo-constructor" | "utxo-private-method"; name: string; utxo?: string };

function declarationKey(declaration: Declared | Private): string {
  if ("UtxoHelper" in declaration) {
    const { owner, index } = declaration.UtxoHelper;
    return JSON.stringify([declarationKey(owner), index]);
  }
  const { kind, module, name } = declaration.Declared;
  return JSON.stringify([kind, module, name]);
}

export function projectCheckedEvents(graph: Graph, entry: string) {
  assert.deepEqual(graph.Modules.entries, [entry]);
  assert.equal(graph.Modules.modules.length, 1);
  const [{ Module: { id, program: { Definitions: { definitions } } } }] = graph.Modules.modules;
  assert.equal(id, entry);
  const declarationOf = (kind: string, name: string): Declared => ({ Declared: { kind, module: id, name } });
  const callables = new Map<string, RoutineIdentity>();
  const bodies: { routine: RoutineIdentity; body: Body }[] = [];
  const { eventIdentity, eventIdentityKey } = eventHelpers;
  const eventDeclarations = new Map<string, ReturnType<typeof eventIdentity>>();
  const events = [];

  for (const definition of definitions) {
    if ("Event" in definition) {
      const { declaration, parameters } = definition.Event;
      const event = eventIdentity(declaration);
      assert.equal(event.module, id);
      eventDeclarations.set(eventIdentityKey(declaration), event);
      events.push({ event, parameters: parameters.map(({ Parameter: { name, ty, slot } }, position) => {
        assert.equal(position, slot);
        return { name, type: ty.toLowerCase() };
      }) });
    } else if ("Script" in definition) {
      const { name, body } = definition.Script;
      const routine = { kind: "script", name } as const;
      callables.set(declarationKey(declarationOf("Coordinator", name)), routine);
      bodies.push({ routine, body });
    } else if ("Test" in definition) {
      const { description: { Named: { value: name } }, body } = definition.Test;
      bodies.push({ routine: { kind: "test", name }, body });
    } else if ("Utxo" in definition) {
      const { name: utxo, parts } = definition.Utxo;
      for (const part of parts) {
        if ("Constructor" in part) {
          const { name, body } = part.Constructor;
          bodies.push({ routine: { kind: "utxo-constructor", utxo, name }, body });
        } else {
          const { declaration, method: { Method: { name, body } } } = part.PrivateMethod;
          assert.deepEqual(declaration.UtxoHelper.owner, declarationOf("Utxo", utxo));
          const routine = { kind: "utxo-private-method", utxo, name } as const;
          callables.set(declarationKey(declaration), routine);
          bodies.push({ routine, body });
        }
      }
    } else {
      assert.ok("Abi" in definition, "Expected an ABI or checked event routine");
    }
  }

  const routines = bodies.map(({ routine, body }) => {
    const operations = [];
    let current = body;
    while ("Discard" in current) {
      const { value, next } = current.Discard;
      if ("Emit" in value) {
        const { event, arguments: args } = value.Emit;
        const target = eventDeclarations.get(eventIdentityKey(event));
        assert.ok(target, "Expected the event to bind to a checked declaration");
        operations.push({ kind: "emit", event: target, arguments: args.map(({ Integer: { value, ty } }) => {
          assert.ok(Number.isSafeInteger(value), "Expected an exact integer literal");
          return { kind: "integer", value: value.toString(), type: ty.toLowerCase() };
        }) });
      } else {
        const { callee, result, arguments: args } = value.Call;
        const target = callables.get(declarationKey(callee.Local.declaration));
        assert.ok(target, "Expected the call to bind to a checked routine");
        assert.equal(result, "Unit");
        assert.deepEqual(args, []);
        operations.push({ kind: "call", target, arguments: [], result: "unit" });
      }
      current = next;
    }
    assert.equal(current.Tail.value, "Unit");
    return { routine, operations };
  });
  return { events, routines };
}

const eventHelpers = await import(join(workspace, "typed-ast/event.ts")) as typeof import("../../../../../typed-ast/event");

if (import.meta.main) {
  const { protocol, inputs } = await Bun.stdin.json() as {
    protocol: string; inputs: { source: { $hex: string }; entry_path: string };
  };
  assert.equal(protocol, "kink-implementation/6");
  const { entry_path: entry } = inputs;
  assert.ok(entries.has(entry), "Expected an original event fixture");
  const source = Buffer.from(inputs.source.$hex, "hex");
  const original = Bun.spawnSync(["git", "show", `${pin}:starstream-to-wasm/tests/inputs/${entry}`], { cwd: repository });
  assert.equal(original.exitCode, 0, original.stderr.toString());
  assert.deepEqual(source, original.stdout, "Expected the exact pinned source bytes");

  let observation: unknown;
  if (Bun.argv[2] === "--native") {
    const oracle = Bun.env.STARSTREAM_WASM_EVENTS_ORACLE ?? join(import.meta.dir, ".native-oracle");
    const result = Bun.spawnSync([oracle, entry], { stdin: source });
    assert.equal(result.exitCode, 0, result.stderr.toString());
    observation = JSON.parse(result.stdout.toString());
  } else {
    const { loadFixtureGraph } = await import(join(workspace, "syntax/kink/workspace-fixture.ts")) as
      typeof import("../../../../../syntax/kink/workspace-fixture");
    const { checkGraph } = await import(join(workspace, "typecheck/run.ts")) as typeof import("../../../../run");
    const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
    const outcome = checkGraph(graph);
    assert.equal(outcome.class, "finished");
    assert.equal(outcome.cells.outcome, "completed");
    assert.deepEqual(outcome.cells.module_diagnostics, []);
    observation = projectCheckedEvents(outcome.cells.typed_module_graph as Graph, entry);
  }
  const diagnostic = JSON.stringify(observation, (_key, value) =>
    value === null || typeof value !== "object" || Array.isArray(value)
      ? value : Object.fromEntries(Object.entries(value).sort(([left], [right]) => left.localeCompare(right))));
  console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
}
