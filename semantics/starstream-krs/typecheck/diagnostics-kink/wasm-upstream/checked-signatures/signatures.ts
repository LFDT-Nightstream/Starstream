type Declaration = { Declared: { module: string; kind: string; name: string } };
type NamedType = { name: string; ty: ValueType };
type Fields = { Named: NamedType }[];
type Members = "End" | { More: { head: ValueType; rest: Members } };
export type ValueType =
  | string
  | { Tuple: { members: Members } }
  | { Record: { fields: Fields } }
  | { Enum: { representation: "Option" | "Result" | "Variant"; variants: { Case: { name: string; payload: ValueType } }[] } }
  | { Resource: { declaration: Declaration } }
  | { ConcreteToken: { declaration: Declaration } }
  | { Abi: { declaration: Declaration } };
type Parameter = { Parameter: NamedType } | { Value: NamedType } | { Resource: {
  name: string; declaration: Declaration;
} };
type Routine = { name: string; parameters: Parameter[]; result: ValueType };
type Method = { Method: Routine };
type UtxoPart =
  | { Constructor: Omit<Routine, "result"> }
  | { PrivateMethod: { method: Method } }
  | { PublicMethod: { method: Method } }
  | { AbiImplementation: { abi: Declaration; methods: Method[] } };
type TokenMember = { Member: Routine & { kind: string } };
type Definition = "Contract"
  | { Helper: Routine }
  | { Script: Routine }
  | { Utxo: { name: string; parts: UtxoPart[] } }
  | { Token: { name: string; members: TokenMember[] } }
  | { Aggregate: { name: string; shape: ValueType } }
  | { Abi: { name: string; methods: Method[] } }
  | { Event: { declaration: { AbiEvent: { abi: string; name: string } }; parameters: Parameter[] } }
  | { Effect: { effect: { Abi: { abi: string; name: string } }; parameters: Parameter[]; result: ValueType } }
  | { HostImports: unknown }
  | { PathDependency: unknown }
  | { Test: unknown };
type SourceModule = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: SourceModule } | { Linked: SourceModule } | { Wasm: unknown })[] } };
type End = { class: string; reason?: string; cells: {
  outcome?: string; typed_module_graph?: CheckedGraph; warnings?: unknown;
} };
type Shape = string | {
  tuple?: Shape[]; record?: [string, Shape][]; enum?: [string, Shape][];
  utxo?: string; token?: string; abi?: string;
};
type Signature = { owner: string | null; role: string; name: string; parameters: [string, Shape][]; result: Shape };
type Facts = { declarations: { kind: string; name?: string; type?: Shape }[]; signatures: Signature[] };

function members(term: Members, module: string): Shape[] {
  if (term === "End") return [];
  const { head, rest } = term.More;
  return [shape(head, module), ...members(rest, module)];
}

function nominal(kind: string, declaration: Declaration, module: string): Shape {
  const id = declaration.Declared;
  if (!id || id.kind.toLowerCase() !== kind || id.module !== module) {
    throw Error("Projection requires a nominal declaration in the selected source module");
  }
  return { [kind]: id.name };
}

function shape(term: ValueType, module: string): Shape {
  if (typeof term === "string") {
    if (term === "AnyUtxo") return "utxo";
    if (term === "AnyToken") return "token";
    if (/^(?:Unit|Bool|[IU](?:8|16|32|64))$/.test(term)) return term.toLowerCase();
    throw Error("Unsupported scalar signature type " + term);
  }
  if ("Tuple" in term) return { tuple: members(term.Tuple.members, module) };
  if ("Record" in term) return { record: term.Record.fields.map(({ Named }) => [Named.name, shape(Named.ty, module)]) };
  if ("Enum" in term) return { enum: term.Enum.variants.map(({ Case }) => [Case.name, shape(Case.payload, module)]) };
  if ("Resource" in term) return nominal("utxo", term.Resource.declaration, module);
  if ("ConcreteToken" in term) return nominal("token", term.ConcreteToken.declaration, module);
  if ("Abi" in term) return nominal("abi", term.Abi.declaration, module);
  throw Error("Unsupported compound signature type " + JSON.stringify(term));
}

function routine(owner: string | null, role: string, { name, parameters, result }: Routine, module: string): Signature {
  return { owner, role, name, result: shape(result, module), parameters: parameters.map(parameter => {
    if ("Resource" in parameter) return [parameter.Resource.name, nominal("utxo", parameter.Resource.declaration, module)];
    const { name, ty } = "Parameter" in parameter ? parameter.Parameter : parameter.Value;
    return [name, shape(ty, module)];
  }) };
}

function sourceModules(graph: CheckedGraph): SourceModule[] {
  return graph.Modules.modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
}

function facts(module: SourceModule): Facts {
  const declarations: Facts["declarations"] = [];
  const signatures: Signature[] = [];
  const add = (owner: string | null, role: string, value: Routine) => signatures.push(routine(owner, role, value, module.id));
  for (const definition of module.program.Definitions.definitions) {
    if (definition === "Contract") declarations.push({ kind: "contract" });
    else if ("Helper" in definition) add(null, "helper", definition.Helper);
    else if ("Script" in definition) add(null, "script", definition.Script);
    else if ("Aggregate" in definition) {
      const { name, shape: aggregate } = definition.Aggregate;
      declarations.push({ kind: "aggregate", name, type: shape(aggregate, module.id) });
    } else if ("Abi" in definition) {
      const { name, methods } = definition.Abi;
      declarations.push({ kind: "abi", name });
      for (const { Method } of methods) add(name, "abi-method", Method);
    } else if ("Event" in definition) {
      const { declaration: { AbiEvent }, parameters } = definition.Event;
      add(AbiEvent.abi, "abi-event", { name: AbiEvent.name, parameters, result: "Unit" });
    } else if ("Effect" in definition) {
      const { effect: { Abi }, parameters, result } = definition.Effect;
      add(Abi.abi, "abi-effect", { name: Abi.name, parameters, result });
    } else if ("Utxo" in definition) {
      const { name, parts } = definition.Utxo;
      declarations.push({ kind: "utxo", name });
      for (const part of parts) {
        if ("Constructor" in part) add(name, "utxo-main", { ...part.Constructor, result: "Unit" });
        else if ("PrivateMethod" in part) add(name, "utxo-private", part.PrivateMethod.method.Method);
        else if ("PublicMethod" in part) add(name, "utxo-public", part.PublicMethod.method.Method);
        else {
          for (const { Method } of part.AbiImplementation.methods) {
            add(`${name}::${part.AbiImplementation.abi.Declared.name}`, "utxo-implementation", Method);
          }
        }
      }
    } else if ("Token" in definition) {
      const { name, members } = definition.Token;
      declarations.push({ kind: "token", name });
      for (const { Member } of members) add(name, "token-" + Member.kind.toLowerCase(), Member);
    } else if (!("Test" in definition || "HostImports" in definition || "PathDependency" in definition)) {
      throw Error("Unknown checked definition kind " + JSON.stringify(definition));
    }
  }
  return { declarations, signatures };
}

export function leadingDiagnostic(end: End): string {
  if (end.class !== "refused" || end.cells.outcome !== "rejected") {
    throw Error("No completed checker rejection");
  }
  if (end.reason === "unbound-name") return "E0001";
  if (end.reason === "abi-method-not-found") return "E0048";
  throw Error("No matching native diagnostic family for " + end.reason);
}

export function hasCheckerWarnings(warnings: unknown): boolean {
  if (!Array.isArray(warnings)) throw Error("Checked graph did not publish a warning list");
  return warnings.length > 0;
}

function checkedGraph(end: End): CheckedGraph {
  if (end.class !== "finished" || end.cells.outcome !== "completed" || !end.cells.typed_module_graph) {
    throw Error("No completed checked module graph: " + (end.reason ?? end.class));
  }
  return end.cells.typed_module_graph;
}

function checkedEntry(end: End): SourceModule {
  const graph = checkedGraph(end);
  const { entries } = graph.Modules;
  if (entries.length !== 1) throw Error("Expected one selected source entry");
  const module = sourceModules(graph).find(node => node.id === entries[0]);
  if (!module) throw Error("Selected source module is absent from the checked graph");
  return module;
}

export function checkedFacts(end: End): Facts {
  return facts(checkedEntry(end));
}

export function checkedScripts(end: End): Routine[] {
  return checkedEntry(end).program.Definitions.definitions.flatMap(definition =>
    definition !== "Contract" && "Script" in definition ? [definition.Script] : []);
}

export function checkedWorkspaceFacts(end: End) {
  const graph = checkedGraph(end);
  const modules = sourceModules(graph);
  if (modules.length !== graph.Modules.modules.length) {
    throw Error("Workspace signature projection requires source modules");
  }
  return {
    entries: graph.Modules.entries,
    modules: modules.map(module => ({ id: module.id, facts: facts(module) })),
  };
}

export function normalize(facts: Facts): Facts {
  function effectName(name: string): string {
    // This signature view compares the emitted effect identity for the fixture's ordinary ASCII identifiers.
    if (!/^[A-Za-z][A-Za-z0-9-]*$/.test(name)) throw Error("Unsupported effect identity in this projection " + name);
    return name.replace(/([a-z])([A-Z])/g, "$1-$2").toLowerCase();
  }
  const signatures = facts.signatures.map(item => item.role === "abi-effect" && item.owner !== null
    ? { ...item, owner: effectName(item.owner), name: effectName(item.name) }
    : item);
  return {
    declarations: facts.declarations.toSorted((a, b) => JSON.stringify([a.kind, a.name]).localeCompare(JSON.stringify([b.kind, b.name]))),
    signatures: signatures.toSorted((a, b) => JSON.stringify([a.owner, a.role, a.name]).localeCompare(JSON.stringify([b.owner, b.role, b.name]))),
  };
}

export function canonicalJSON(value: unknown): string {
  return JSON.stringify(value, (_key, current) =>
    !current || typeof current !== "object" || Array.isArray(current) ? current
      : Object.fromEntries(Object.entries(current).sort(([a], [b]) => a.localeCompare(b))));
}
