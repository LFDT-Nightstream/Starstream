import { deepStrictEqual, ok } from "node:assert/strict";
import { join, resolve } from "node:path";
import { eventIdentity, eventIdentityKey, type CheckedEvent, type EventDeclaration } from "../../../typed-ast/event";

export const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const repository = resolve(import.meta.dir, "../../../../..");
export const entry = "token_mint_burn.star";
export const sourcePath = `starstream-to-wasm/tests/inputs/${entry}`;
export const nativeOracle = join(import.meta.dir, ".native-oracle");

export function pinnedSource() {
  const source = Bun.spawnSync(["git", "show", `${revision}:${sourcePath}`], { cwd: repository });
  if (source.exitCode !== 0) throw new Error(source.stderr.toString());
  return Buffer.from(source.stdout);
}

type EventDefinition = CheckedEvent<{ Parameter?: { ty: string } }>;
type CheckedModule = { id: string; program: { Definitions: { definitions: Partial<EventDefinition>[] } } };
type CheckedGraph = { Modules: { modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };

export function assertU64TokenEvent(graph: unknown, declaration: EventDeclaration) {
  const module = (graph as CheckedGraph).Modules.modules.map(term => "Module" in term ? term.Module : term.Linked)
    .find(({ id }) => id === eventIdentity(declaration).module);
  const key = eventIdentityKey(declaration);
  const definition = module?.program.Definitions.definitions.find(({ Event }) =>
    Event !== undefined && eventIdentityKey(Event.declaration) === key)?.Event;
  ok(definition, `No checked event matching ${key}`);
  deepStrictEqual(definition.parameters.map(({ Parameter }) => Parameter?.ty), ["U64"]);
}

export function declaration(kind: string, name: string, module = entry) {
  return { Declared: { kind, module, name } };
}

export const mintTarget = declaration("TokenMint", "MyToken::my_mint");
export const burnTarget = declaration("TokenBurn", "MyToken::my_burn");
export function mint(target = mintTarget, arguments_: unknown[] = []) {
  return { MintToken: { target, arguments: arguments_ } };
}
export const mintAndBurn = [mint(), { BurnToken: { id: 0, target: burnTarget, arguments: [] } }];
