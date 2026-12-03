import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { basename, join } from "node:path";
import { readToml } from "../../../../kink-evidence.ts";
import { parseExactJson, runDefinition } from "../../../../krs-run.ts";
import { loadModuleGraph } from "../../../../syntax/module-graph.ts";
import { elaborateGraph } from "../../../run.ts";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type Target = { declaration: Declaration };
type CheckedType = string | { Record: { fields: { Named: NameType }[] } } | { Resource: Target };
type NameType = { name: string; ty: CheckedType };
type Parameter = { Parameter: NameType & { slot: number } } | { Value: NameType & { slot: number } };
type Reference = { slot: number; ty: CheckedType };
type FactType = string | { record: { name: string; type: FactType }[] } | { utxo: string };
type Expression =
  | "Unit"
  | { Integer: { ty: string; value: number | { $int: string } } }
  | { Boolean: { value: boolean } }
  | { Argument: Reference }
  | { Local: Reference }
  | { ValueArgument: Reference }
  | { ValueLocal: Reference }
  | { Record: { fields: Expression[]; ty: CheckedType } }
  | { RecordField: { receiver: Expression; index: number; ty: CheckedType } }
  | { StorageRead: { field: string; ty: string } }
  | { Disclose: { value: Expression } }
  | { Binary: { op: string; ty: string; left: Expression; right: Expression } }
  | { Call: {
    callee: { Local: Target } | { Constructor: Target };
    arguments: Expression[];
    result: CheckedType;
  } }
  | { MethodCall: {
    receiver: Expression;
    callee: { Method: Target };
    arguments: Expression[];
    result: CheckedType;
  } };
type Body =
  | "Resume"
  | { Tail: { value: Expression } }
  | { Return: { value: Expression } }
  | { Let: NameType & { mutable: boolean; slot: number; value: Expression; next: Body } }
  | { LetValue: NameType & { mutable: boolean; slot: number; value: Expression; next: Body } }
  | { Assign: { slot: number; value: Expression; next: Body } }
  | { Discard: { value: Expression | "Error"; next: Body } }
  | { StorageWrite: { field: string; value: Expression; next: Body } }
  | { Yield: { abis: Declaration[]; next: Body } }
  | { If: { condition: Expression; yes: Body; no: Body } }
  | { IfThen: { condition: Expression; yes: Body; no: Body; next: Body } }
  | { While: { condition: Expression; body: Body; next: Body } };
type Routine = { name: string; parameters: Parameter[]; body: Body };
type ReturningRoutine = Routine & { result: CheckedType };
type AbiSignature = Omit<ReturningRoutine, "body">;
type UtxoPart = { Constructor: Routine } | { PublicMethod: { method: { Method: ReturningRoutine } } }
  | { AbiImplementation: { abi: Declaration; methods: { Method: ReturningRoutine }[]; method_order: string[] } };
type Definition =
  | { Helper: ReturningRoutine }
  | { Script: ReturningRoutine }
  | { Aggregate: { name: string; shape: CheckedType } }
  | { Abi: { name: string; methods: { Method: AbiSignature }[] } }
  | { Utxo: { name: string; fields: { Field: NameType }[]; parts: UtxoPart[] } };
type CheckedProgram = { Definitions: { definitions: Definition[] } };
type CheckedGraph = { Modules: { modules: { Module: { id: string; program: CheckedProgram } }[] } };
type AbiDeclarations = { names: Set<string>; module?: string };
type Scope = { parameters: Map<number, NameType>; locals: Map<number, NameType>; fields: Map<string, CheckedType>; abis: AbiDeclarations };
type ExpressionFact = { kind: string; type: FactType; [field: string]: unknown };
type BlockFacts = { statements: unknown[]; result: ExpressionFact };
type Request = {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string; fixture_sources?: { $hex: string }[] };
};

const arithmeticOperators = new Map([["Add", "+"], ["Multiply", "*"]]);
const comparisonOperators = new Map([["Less", "<"], ["Greater", ">"], ["GreaterEqual", ">="], ["Equal", "=="]]);
const unit = { kind: "unit", type: "unit" };

function resolvedType(ty: CheckedType): FactType {
  if (typeof ty !== "string" && "Record" in ty) {
    return { record: ty.Record.fields.map(({ Named: { name, ty } }) => ({ name, type: resolvedType(ty) })) };
  }
  if (typeof ty !== "string" && "Resource" in ty) return { utxo: resource(ty).name };
  if (typeof ty !== "string") throw new Error(`Unsupported checked type ${JSON.stringify(ty)}`);
  if (!/^(?:Unit|Bool|[IU](?:8|16|32|64))$/.test(ty)) throw new Error(`Unsupported scalar type ${ty}`);
  return ty.toLowerCase();
}

function exactInteger(value: number | { $int: string }): string {
  if (typeof value === "object" && "$int" in value) return value.$int;
  if (typeof value === "object" && JSON.isRawJSON(value)) return JSON.stringify(value);
  if (typeof value === "number" && Number.isSafeInteger(value)) return String(value);
  throw new Error("Expected an exact checked integer literal");
}

function recordFields(ty: FactType) {
  if (typeof ty === "string" || !("record" in ty)) throw new Error(`Expected a checked record, received ${JSON.stringify(ty)}`);
  return ty.record;
}

function resource(ty: CheckedType) {
  if (typeof ty !== "string" && "Resource" in ty && ty.Resource.declaration.Declared.kind === "Utxo") {
    return ty.Resource.declaration.Declared;
  }
  throw new Error("Expected a concrete checked UTXO type");
}

function resourceMember({ declaration: { Declared: target } }: Target, ty: CheckedType, kind: "Constructor" | "Method") {
  const owner = resource(ty);
  const [name, member, ...rest] = target.name.split("::");
  if (target.kind !== kind || target.module !== owner.module || name !== owner.name || !member || rest.length) {
    throw new Error(`Expected ${kind} in ${owner.name}, received ${target.name}`);
  }
  return { owner: owner.name, name: member };
}

function binding(bindings: Map<number, NameType>, slot: number): NameType {
  const target = bindings.get(slot);
  if (!target) throw new Error(`No lexical binding for slot ${slot}`);
  return target;
}

function abiName({ Declared }: Declaration, abis: AbiDeclarations): string {
  if (Declared.kind !== "Abi" || !abis.names.has(Declared.name) || (abis.module !== undefined && Declared.module !== abis.module)) {
    throw new Error(`Expected a local ABI declaration, got ${JSON.stringify(Declared)}`);
  }
  return Declared.name;
}

function expression(term: Expression, scope: Scope): ExpressionFact {
  if (term === "Unit") return unit;
  if ("Integer" in term) return { kind: "integer", type: resolvedType(term.Integer.ty) };
  if ("Boolean" in term) return { kind: "boolean", type: "bool", value: term.Boolean.value };
  if ("Argument" in term || "ValueArgument" in term) {
    const { slot, ty } = "Argument" in term ? term.Argument : term.ValueArgument;
    return { kind: "parameter", name: binding(scope.parameters, slot).name, type: resolvedType(ty) };
  }
  if ("Local" in term || "ValueLocal" in term) {
    const { slot, ty } = "Local" in term ? term.Local : term.ValueLocal;
    return { kind: "local", name: binding(scope.locals, slot).name, type: resolvedType(ty) };
  }
  if ("Record" in term) {
    const type = resolvedType(term.Record.ty);
    const fields = recordFields(type);
    if (term.Record.fields.length !== fields.length) throw new Error("Checked record width differs from its initializer");
    return { kind: "record", type, fields: term.Record.fields.map((value, index) => ({
      name: fields[index].name, value: literalFact(value, scope),
    })) };
  }
  if ("RecordField" in term) {
    const { receiver: value, index, ty } = term.RecordField;
    const receiver = expression(value, scope);
    const field = recordFields(receiver.type)[index];
    if (!field) throw new Error(`Checked record has no field at ${index}`);
    return { kind: "field", type: resolvedType(ty), receiver, name: field.name, index };
  }
  if ("StorageRead" in term) {
    const { field, ty } = term.StorageRead;
    if (!scope.fields.has(field)) throw new Error(`No declared storage field ${field}`);
    return { kind: "storage", name: field, type: resolvedType(ty) };
  }
  if ("Disclose" in term) {
    const value = expression(term.Disclose.value, scope);
    return { kind: "disclose", type: value.type, value };
  }
  if ("Binary" in term) {
    const { op, ty, left, right } = term.Binary;
    const arithmetic = arithmeticOperators.get(op);
    const operator = arithmetic ?? comparisonOperators.get(op);
    if (!operator) throw new Error(`Unsupported binary operator ${op}`);
    const operand = arithmetic ? expression : literalFact;
    const leftFact = operand(left, scope);
    return {
      kind: "binary",
      type: arithmetic ? resolvedType(ty) : "bool",
      operator,
      operandType: leftFact.type,
      left: leftFact,
      right: operand(right, scope),
    };
  }
  if ("Call" in term) {
    const { arguments: args, callee, result } = term.Call;
    if ("Constructor" in callee) {
      const target = resourceMember(callee.Constructor, result, "Constructor");
      return { kind: "construct", target, type: resolvedType(result), arguments: args.map((arg) => literalFact(arg, scope)) };
    }
    const declaration = callee.Local.declaration.Declared;
    if (declaration?.kind !== "Helper") throw new Error("Expected an ordinary helper callee");
    return { kind: "call", name: declaration.name, type: resolvedType(result), arguments: args.map((arg) => expression(arg, scope)) };
  }
  if ("MethodCall" in term) {
    const { receiver, callee, arguments: args, result } = term.MethodCall;
    if (typeof receiver === "string" || !("Call" in receiver) || !("Constructor" in receiver.Call.callee)) {
      throw new Error("Expected a method on a directly constructed UTXO");
    }
    const target = resourceMember(callee.Method, receiver.Call.result, "Method");
    return { kind: "public-method", target, type: resolvedType(result), receiver: expression(receiver, scope),
      arguments: args.map((arg) => literalFact(arg, scope)) };
  }
  throw new Error(`Unsupported expression ${JSON.stringify(term)}`);
}

function literalFact(term: Expression, scope: Scope): ExpressionFact {
  const fact = expression(term, scope);
  return typeof term !== "string" && "Integer" in term
    ? { ...fact, value: exactInteger(term.Integer.value) }
    : fact;
}

function scalarMatch(slot: number, subject: ExpressionFact, body: Body, scope: Scope): ExpressionFact {
  const arms: { pattern: ExpressionFact; body: BlockFacts }[] = [];
  let tail = body;
  while ("If" in tail) {
    const { condition, yes, no } = tail.If;
    if (typeof condition === "string" || !("Binary" in condition)) break;
    const { op, left, right } = condition.Binary;
    if (op !== "Equal" || typeof left === "string" || !("Local" in left) || left.Local.slot !== slot ||
      typeof right === "string" || !("Integer" in right || "Boolean" in right)) break;
    if (resolvedType(left.Local.ty) !== subject.type) throw new Error("Match subject slot type changed");
    arms.push({ pattern: literalFact(right, scope), body: block(yes, scope) });
    tail = no;
  }
  if (!arms.length) throw new Error(`Unbound assignment target ${slot} lacks a match discriminator`);
  const fallback = block(tail, scope);
  return { kind: "match", type: fallback.result.type, subject, arms, fallback };
}

function block(body: Body, outer: Scope): BlockFacts {
  const scope = { ...outer, locals: new Map(outer.locals) };
  const statements: unknown[] = [];
  let current = body;
  while (true) {
    if (current === "Resume") {
      statements.push({ kind: "resume" });
      return { statements, result: unit };
    }
    if ("Tail" in current) return { statements, result: expression(current.Tail.value, scope) };
    if ("Return" in current) {
      statements.push({ kind: "return", value: literalFact(current.Return.value, scope) });
      return { statements, result: unit };
    }
    if ("Let" in current || "LetValue" in current) {
      const { name, slot, ty, mutable, value, next } = "Let" in current ? current.Let : current.LetValue;
      statements.push({ kind: "bind", name, type: resolvedType(ty), mutable, value: expression(value, scope) });
      scope.locals.set(slot, { name, ty });
      current = next;
    } else if ("Assign" in current) {
      const { slot, value, next } = current.Assign;
      if (!scope.locals.has(slot)) return { statements, result: scalarMatch(slot, expression(value, scope), next, scope) };
      const { name, ty } = binding(scope.locals, slot);
      statements.push({ kind: "assign", name, type: resolvedType(ty), value: expression(value, scope) });
      current = next;
    } else if ("Discard" in current) {
      const { value, next } = current.Discard;
      if (value === "Error") {
        statements.push({ kind: "trap" });
        return { statements, result: unit };
      }
      statements.push({ kind: "discard", value: literalFact(value, scope) });
      current = next;
    } else if ("StorageWrite" in current) {
      const { field, value, next } = current.StorageWrite;
      const ty = scope.fields.get(field);
      if (ty === undefined) throw new Error(`No declared storage field ${field}`);
      statements.push({ kind: "storage-write", name: field, type: resolvedType(ty), value: expression(value, scope) });
      current = next;
    } else if ("Yield" in current) {
      statements.push({ kind: "yield", abis: current.Yield.abis.map(abi => abiName(abi, scope.abis)) });
      current = current.Yield.next;
    } else if ("If" in current || "IfThen" in current) {
      const branch = "If" in current ? current.If : current.IfThen;
      const yes = block(branch.yes, scope);
      const no = block(branch.no, scope);
      const conditional = { kind: "if", condition: expression(branch.condition, scope), yes, no };
      if (yes.result.type !== "unit" || no.result.type !== "unit") {
        if ("IfThen" in current || JSON.stringify(yes.result.type) !== JSON.stringify(no.result.type)) {
          throw new Error("Expected independently compatible tail branch results");
        }
        return { statements, result: { ...conditional, type: yes.result.type } };
      }
      statements.push(conditional);
      if ("If" in current) return { statements, result: unit };
      current = current.IfThen.next;
    } else if ("While" in current) {
      const loop = current.While;
      statements.push({ kind: "while", condition: expression(loop.condition, scope), body: block(loop.body, scope) });
      current = loop.next;
    } else {
      throw new Error(`Unsupported checked body ${JSON.stringify(current)}`);
    }
  }
}

function parameterTerm(parameter: Parameter) {
  return "Parameter" in parameter ? parameter.Parameter : parameter.Value;
}

function typedParameters(parameters: NameType[]) {
  return parameters.map(({ name, ty }) => ({ name, type: resolvedType(ty) }));
}

function routine(routine: Routine, fields: Scope["fields"], abis: AbiDeclarations) {
  const parameters = new Map(routine.parameters.map(parameterTerm).map(param => [param.slot, param]));
  return {
    name: routine.name,
    parameters: typedParameters([...parameters.values()]),
    body: block(routine.body, { parameters, locals: new Map(), fields, abis }),
  };
}

function krsFacts(program: CheckedProgram, module?: string) {
  const definitions = program.Definitions.definitions;
  if (!definitions.length) throw new Error("Expected a checked helper or UTXO");
  const abis = { names: new Set(definitions.flatMap(definition => "Abi" in definition ? [definition.Abi.name] : [])), module };
  const methodFacts = (method: ReturningRoutine, fields: Scope["fields"]) =>
    ({ ...routine(method, fields, abis), result: resolvedType(method.result) });
  return definitions.map((definition) => {
    if ("Helper" in definition) return methodFacts(definition.Helper, new Map());
    if ("Script" in definition) {
      return { kind: "script", ...methodFacts(definition.Script, new Map()) };
    }
    if ("Aggregate" in definition) {
      const { name, shape } = definition.Aggregate;
      return { kind: "record", name, fields: recordFields(resolvedType(shape)) };
    }
    if ("Abi" in definition) {
      const { name, methods } = definition.Abi;
      return { kind: "abi", name, methods: methods.map(({ Method }) => ({
        name: Method.name, parameters: typedParameters(Method.parameters.map(parameterTerm)), result: resolvedType(Method.result),
      })) };
    }
    if ("Utxo" in definition) {
      const { name, fields, parts } = definition.Utxo;
      const storage = new Map(fields.map(({ Field }) => [Field.name, Field.ty]));
      const constructors = [];
      const publicMethods = [];
      const implementations = [];
      for (const part of parts) {
        if ("Constructor" in part) constructors.push(routine(part.Constructor, storage, abis));
        else if ("PublicMethod" in part) {
          publicMethods.push(methodFacts(part.PublicMethod.method.Method, storage));
        } else if ("AbiImplementation" in part) {
          const { abi, methods, method_order } = part.AbiImplementation;
          implementations.push({ abi: abiName(abi, abis), methodOrder: method_order,
            methods: methods.map(({ Method }) => methodFacts(Method, storage)) });
        } else throw new Error("Expected a checked UTXO constructor, public method, or ABI implementation");
      }
      return {
        kind: "utxo",
        name,
        fields: fields.map(({ Field: field }) => ({ name: field.name, type: resolvedType(field.ty) })),
        constructors,
        ...(publicMethods.length ? { publicMethods } : {}),
        ...(implementations.length ? { implementations } : {}),
      };
    }
    throw new Error("Expected a checked helper or UTXO");
  });
}

async function sourceFor(raw: string): Promise<string> {
  const { protocol, inputs: { source, entry_path: entryPath } } = JSON.parse(raw) as Request;
  const test = basename(entryPath, ".star");
  if (protocol !== "kink-implementation/6" || entryPath !== `${test}.star`) {
    throw new Error("Expected an original typechecker source by case name");
  }
  if (Bun.argv.includes("--wasm-fixtures")) {
    const fixture = await Bun.file(join(import.meta.dir, "../../../../../../starstream-to-wasm/tests/inputs", entryPath)).bytes();
    if (Buffer.from(fixture).toString("hex") !== source.$hex) {
      throw new Error(`${entryPath} must use the exact original Wasm fixture bytes`);
    }
    return Buffer.from(fixture).toString();
  }
  const selector = `typecheck::tests::${test}`;
  const upstream = await readToml<{ program: { id: string; text: string }[] }>(join(import.meta.dir, "../FLOW.toml"));
  const fixture = upstream.program.find(({ id }) => id === selector);
  if (!fixture || Buffer.from(fixture.text).toString("hex") !== source.$hex) {
    throw new Error(`${selector} must use the exact pinned source bytes`);
  }
  return fixture.text;
}

async function observe(source: string) {
  if (Bun.argv[2] === "--native") {
    const oracle = join(import.meta.dir, ".native-oracle");
    const result = Bun.spawnSync([oracle], { stdin: Buffer.from(source), stdout: "pipe", stderr: "pipe" });
    if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
    return JSON.parse(result.stdout.toString());
  }
  const directory = await mkdtemp(join(tmpdir(), "starstream-upstream-checked-facts-"));
  try {
    const file = join(directory, "main.star");
    await Bun.write(file, source);
    if (Bun.argv.includes("--wasm-fixtures")) {
      const graph = elaborateGraph(loadModuleGraph(file, directory)) as CheckedGraph;
      const [entry, ...rest] = graph.Modules.modules;
      if (!entry?.Module || rest.length) throw new Error("Expected one checked source entry without imports");
      return krsFacts(entry.Module.program, entry.Module.id);
    }
    const end = runDefinition("starstream-typecheck", "main", file);
    if (end.class !== "finished" || end.cells.typed_program === undefined) {
      throw new Error(`Checked program unavailable (${end.reason ?? end.class})`);
    }
    return krsFacts(end.cells.typed_program as CheckedProgram);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

function canonicalJson(value: unknown): string {
  return JSON.stringify(value, (_key, current) => {
    if (current === null || typeof current !== "object" || Array.isArray(current)) return current;
    return Object.fromEntries(Object.keys(current).sort().map((key) => [key, current[key]]));
  });
}

function preparedFacts({ inputs }: Request, source: string) {
  if (inputs.fixture_sources?.length !== 1) throw new Error("Expected one prepared checked program");
  const [{ $hex }] = inputs.fixture_sources;
  const receipt = parseExactJson(Buffer.from($hex, "hex").toString()) as {
    source_sha256: string;
    definition: { package: string; facet: string; sha256: string; facade_revision: string };
    checked_program: CheckedProgram;
  };
  const sourceDigest = new Bun.CryptoHasher("sha256").update(source).digest("hex");
  if (receipt.source_sha256 !== sourceDigest) throw new Error("Checked program source digest differs");
  const { package: name, facet, sha256, facade_revision: revision } = receipt.definition;
  if (name !== "starstream-typecheck" || facet !== "main" || !/^[a-f0-9]{64}$/.test(sha256) ||
    !/^[a-f0-9]{40}$/.test(revision)) throw new Error("Expected a prepared starstream-typecheck:main definition identity");
  return krsFacts(receipt.checked_program);
}

try {
  const raw = await Bun.stdin.text();
  const source = await sourceFor(raw);
  const facts = Bun.argv[2] === "--prepared" ? preparedFacts(JSON.parse(raw) as Request, source) : await observe(source);
  // The shared source-input facet exposes one string cell for peer observations.
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
