import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { capture, control, packageDirectory, source, sourcePath, target } from "./fixture";

const [{ loadModuleGraph }, { elaborateGraph }, { interpretProgram }] = await Promise.all([
  import(join(packageDirectory, "syntax/module-graph.ts")),
  import(join(packageDirectory, "typecheck/run.ts")),
  import(join(packageDirectory, "interpret/run.ts")),
]);
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const nestedSource = new TextDecoder().decode(await source(capture));
const controlSource = new TextDecoder().decode(await source(control));
assert.equal(nestedSource.split("input + inner_value").length, 2);
assert.equal(controlSource, nestedSource.replace("input + inner_value", "inner_value"));

type Expr = Record<string, unknown>;
type Clause = { effect: unknown; parameters: unknown[]; body: Body; captures?: unknown[] };
type Handler = { Clause?: Clause; CapturingClause?: Clause };
type Body = { TryWith?: { handlers: Handler[] }; Tail?: { value: Expr } };
type Artifact = { Modules: { modules: { Module: { id: string; program: {
  Definitions: { definitions: { Test?: { body: Body } }[] };
} } }[] } };
type Effect = { Abi: { abi: string; name: string } };
type Event = { process: unknown; effect?: Effect; effects?: Effect[]; arguments?: unknown; ty?: string; value?: unknown };
type Guest = { effect_scopes: unknown[]; trace: {
  application_events: { Emit: { process: unknown; declaration: unknown; values: unknown[] } }[];
  instance_events: Record<string, Event>[];
} };
const effect = (name: string) => ({ Abi: { abi: "effects", name } });
const parameter = (name: string) => ({ Parameter: { name, slot: 0, ty: "I64" } });
const argument = { Argument: { slot: 0, ty: "I64" } };

function handler(body?: Body) {
  const handlers = body?.TryWith?.handlers;
  assert.ok(handlers);
  assert.equal(handlers.length, 1);
  return handlers[0];
}

for (const entry of [capture, control] as const) {
  const artifact = elaborateGraph(loadModuleGraph(sourcePath(entry))) as Artifact;
  const module = artifact.Modules.modules.find(({ Module }) => Module.id === entry)?.Module;
  const outer = handler(module?.program.Definitions.definitions.find(({ Test }) => Test)?.Test?.body);
  assert.ok(outer.Clause);
  assert.equal(outer.CapturingClause, undefined);
  assert.deepEqual(outer.Clause.effect, effect("outer"));
  assert.deepEqual(outer.Clause.parameters, [parameter("input")]);

  const inner = handler(outer.Clause.body);
  const clause = entry === capture ? inner.CapturingClause : inner.Clause;
  assert.ok(clause);
  assert.deepEqual(clause.effect, effect("inner"));
  assert.deepEqual(clause.parameters, [parameter("inner_value")]);
  if (entry === capture) {
    assert.deepEqual(clause.captures, [argument]);
    assert.deepEqual(clause.body.Tail?.value, {
      Binary: { op: "Add", ty: "I64", left: { CaptureRead: { slot: 1, ty: "I64" } }, right: argument },
    });
  } else {
    assert.equal(inner.CapturingClause, undefined);
    assert.deepEqual(clause.body.Tail?.value, argument);
  }

  const id = entry.slice(0, -5);
  const invocation = { RunTest: target(entry) };
  const invocationToml = `{ RunTest = { module = ${JSON.stringify(entry)}, index = 0 } }`;
  await Bun.write(join(generated, id + ".typed.json"), JSON.stringify(artifact));
  await Bun.write(join(generated, id + ".toml"), `[provenance]
found_by = "Source graph checked a nested handler's lexical argument binding."

[inputs]
PGM = { "$data-file" = ${JSON.stringify(id + ".typed.json")} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [${invocationToml}]
`);
  if (!Bun.argv.includes("--exercise")) continue;
  const result = interpretProgram(artifact, [invocation], entry);
  assert.equal(result.class, "finished", result.reason);
  assert.equal(result.cells.outcome, "completed");
  const guest = result.cells.guest as Guest;
  assert.deepEqual(guest.effect_scopes, []);
  const process = { Coordinator: { id: 0, declaration: { EmbeddedTest: target(entry) } } };
  const firstValue = entry === capture ? 14 : 3;
  assert.deepEqual(guest.trace.application_events, [firstValue, 11].map(value => ({
    Emit: { process, declaration: { AbiEvent: { module: entry, abi: "Effects", name: "Log" } }, values: [value] },
  })));
  const scope = (name: string) => ({ OpenEffectScope: { effects: [effect(name)], process } });
  const phase = (name: string, kind: string, value: { arguments: number[] } | { ty: string; value: number }) =>
    ({ [kind]: { effect: effect(name), process, ...value } });
  const close = { CloseEffectScope: { process } };
  const effectEvents = guest.trace.instance_events.filter((event) => !("Enter" in event) && !("Return" in event));
  assert.deepEqual(effectEvents, [
    scope("outer"), phase("outer", "RaiseEffect", { arguments: [11] }), phase("outer", "EnterEffect", { arguments: [11] }),
    scope("inner"), phase("inner", "RaiseEffect", { arguments: [3] }), phase("inner", "EnterEffect", { arguments: [3] }),
    phase("inner", "ReturnEffect", { ty: "I64", value: firstValue }), phase("inner", "ResumeEffect", { ty: "I64", value: firstValue }), close,
    phase("outer", "ReturnEffect", { ty: "I64", value: 11 }), phase("outer", "ResumeEffect", { ty: "I64", value: 11 }), close,
  ]);
  await Bun.write(join(generated, id + ".guest.json"), JSON.stringify(result));
  console.log(JSON.stringify({ entry, capture_slot: entry === capture ? 1 : null, emitted: [firstValue, 11], scopes_closed: true }));
}
