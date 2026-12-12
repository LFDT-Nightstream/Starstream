import { expect, test } from "bun:test";
import { join } from "node:path";
import { runDefinition } from "../krs-run";
import { interpretProgram } from "./run";

type Event = Record<string, { effect?: unknown; value?: unknown }>;
type Guest = { effect_scopes: unknown[]; trace: { instance_events: Event[] }; resources: { tokens: Record<string, unknown> } };

// These controls vary one field of an existing checked input. The checker
// need not be able to produce the altered artifact.
async function fixture(path: string) {
  const dir = join(import.meta.dir, "kink", path, "..");
  const { inputs } = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "kink", path)).text());
  for (const [key, value] of Object.entries(inputs)) {
    if (value && typeof value === "object" && "$data-file" in value) {
      inputs[key] = await Bun.file(join(dir, String(value["$data-file"]))).json();
    }
  }
  return inputs;
}

test("duplicate declared token stops before entry and preserves the first token", async () => {
  const inputs = await fixture("refused/token-runtime-coverage-load-declared-duplicate-id.toml");
  const run = () => runDefinition("starstream-interpret", "run",
    ...Object.entries(inputs).flatMap(([key, value]) => ["--input", key + "=" + JSON.stringify(value)]));
  const bad = run();
  expect(bad.class).toBe("refused");
  expect(bad.cells.guest_outcome).toEqual({ Refused: { reason: "invalid-token-input" } });
  const guest = bad.cells.guest as Guest;
  expect(guest.resources.tokens).toEqual({ 12: { Token: {
    index: 0, interface: 3, owner: "Detached", storage: { Record: { fields: [42] } },
    callbacks: { Callbacks: { attach: "Noop", detach: "Noop" } },
  } } });
  expect(guest.trace.instance_events.flatMap(Object.keys)).toEqual(["Load", "TokenLoaded"]);

  inputs.TOKEN_INPUTS[1].Declared.id = 13;
  const good = run();
  expect(good.cells.outcome).toBe("completed");
  const next = good.cells.guest as Guest;
  expect(next.trace.instance_events.flatMap(Object.keys).slice(0, 4))
    .toEqual(["Load", "TokenLoaded", "DeclaredTokenLoaded", "Enter"]);
  expect(next.resources.tokens[12]).toMatchObject({ Token: { owner: { Attached: { utxo: 7 } } } });
  expect(next.resources.tokens[13]).toMatchObject({ Declared: { index: 1, owner: "Detached" } });
}, 120_000);

for (const [name, result] of [
  ["cross-component-structural-effect-match", 42],
  ["wit-effect-handler-match", 7],
] as const) {
  test(name + " observes the handler result before the continuation discards it", async () => {
    const { PGM, ACTIONS, ENTRY } = await fixture("cases/effects/" + name + ".toml");
    const run = () => interpretProgram(PGM, ACTIONS, ENTRY);
    const matched = run();
    expect(matched.cells.guest_outcome).toEqual({ Returned: { ty: "I64", value: 0, resources: {} } });
    const guest = matched.cells.guest as Guest;
    expect(guest.effect_scopes).toEqual([]);
    const events = guest.trace.instance_events;
    expect(events.flatMap(Object.keys).slice(1, 6))
      .toEqual(["OpenEffectScope", "RaiseEffect", "EnterEffect", "ReturnEffect", "ResumeEffect"]);
    const effect = events[2].RaiseEffect.effect;
    expect(events[4].ReturnEffect).toMatchObject({ effect, value: result });
    expect(events[5].ResumeEffect).toMatchObject({ effect, value: result });

    if (name === "wit-effect-handler-match") {
      const body = PGM.Modules.modules[0].Module.program.Definitions.definitions[1].Script.body;
      body.TryWith.handlers[0].Clause.effect.Wit.interface = "other";
      const missed = run();
      expect(missed.cells.guest_outcome).toEqual({ Trapped: { kind: "unhandled-effect" } });
      const rejected = missed.cells.guest as Guest;
      expect(rejected.trace.instance_events.flatMap(Object.keys)).toEqual(["Enter", "OpenEffectScope", "RaiseEffect", "Trap"]);
      expect(rejected.trace.instance_events[2].RaiseEffect.effect).toEqual(effect);
      expect(rejected.effect_scopes).toEqual([]);
    }
  }, 120_000);
}
