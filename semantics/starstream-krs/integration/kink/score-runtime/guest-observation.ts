import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { componentEventName, eventIdentity, eventIdentityKey, type CheckedEvent } from "../../../typed-ast/event";
import type { RuntimeTrace } from "../handoffs/guest-transaction";
import { entry } from "./fixture";

type EventDefinition = CheckedEvent<{ Parameter: { ty: string } }>;
export type CheckedGraph = {
  Modules: { modules: { Module: { id: string; program: { Definitions: { definitions: unknown[] } } } }[] };
};

export function hostExecutionTrace(cells: Record<string, unknown>) {
  const guest = cells.guest as { k: unknown; effect_scopes: unknown[]; trace: RuntimeTrace };
  deepStrictEqual(cells.invocations, []);
  deepStrictEqual(guest.k, { $seq: [] });
  deepStrictEqual(guest.effect_scopes, []);
  // A host constructor or rehydration supplies an input handle. A guest Create publishes an output.
  ok(!guest.trace.instance_events.some(event => "Create" in event), "Unexpected Score UTXO output");
  return guest.trace;
}

export function eventProjection(artifact: CheckedGraph) {
  const module = artifact.Modules.modules.find(({ Module }) => Module.id === entry)?.Module;
  ok(module);
  const events = module.program.Definitions.definitions.filter(
    (definition): definition is EventDefinition =>
      typeof definition === "object" && definition !== null && "Event" in definition,
  );
  const signatures = new Map(events.map(({ Event }) =>
    [eventIdentityKey(Event.declaration), Event.parameters.map(({ Parameter }) => Parameter.ty)]));
  return ({ Emit: { declaration, values } }: RuntimeTrace["application_events"][number]) => {
    strictEqual(eventIdentity(declaration).module, entry);
    const { abi, name } = componentEventName(declaration);
    strictEqual(abi, "score");
    const types = signatures.get(eventIdentityKey(declaration));
    ok(types);
    strictEqual(values.length, types.length);
    return { name, values: values.map((value, index) => ({ ty: types[index], value })) };
  };
}
