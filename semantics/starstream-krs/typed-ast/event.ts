import { runDefinition } from "../krs-run";

export type EventDeclaration = { AbiEvent: { module: string; abi: string; name: string } };
export type CheckedEvent<Parameter> = { Event: { declaration: EventDeclaration; parameters: Parameter[] } };
type ComponentEventName = { abi: string; name: string };

export function eventIdentity(declaration: EventDeclaration) {
  const identity = declaration.AbiEvent;
  if (typeof identity?.module !== "string" || typeof identity.abi !== "string" || typeof identity.name !== "string") {
    throw new Error("Expected a resolved ABI event declaration");
  }
  return identity;
}

export function eventIdentityKey(declaration: EventDeclaration) {
  const { module, abi, name } = eventIdentity(declaration);
  return JSON.stringify([module, abi, name]);
}

const projected = new Map<string, ComponentEventName>();

export function componentEventName(declaration: EventDeclaration): ComponentEventName {
  const key = eventIdentityKey(declaration);
  const known = projected.get(key);
  if (known) return known;
  const result = runDefinition("starstream-typed-ast", "event-interface",
    "--input", `PGM=${JSON.stringify(declaration)}`);
  const term = result.cells.name as { Event: ComponentEventName } | undefined;
  const name = term?.Event;
  if (typeof name?.abi !== "string" || typeof name.name !== "string") {
    throw new Error(`Component name unavailable for event ${key}`);
  }
  projected.set(key, name);
  return name;
}
