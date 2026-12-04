import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { basename, join } from "node:path";
import { readToml } from "../../../../kink-evidence.ts";
import { parseExactJson, runDefinition } from "../../../../krs-run.ts";
import { loadModuleGraph } from "../../../../syntax/module-graph.ts";
import { eventIdentity, eventIdentityKey, type CheckedEvent, type EventDeclaration } from "../../../../typed-ast/event.ts";
import { elaborateGraph } from "../../../run.ts";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type Target = { declaration: Declaration };
type PrivateMethodDeclaration = { UtxoHelper: { owner: Declaration; index: number } };
type AbiMethodDeclaration = { UtxoAbiMethod: { owner: Declaration; abi: Declaration; name: string } };
type PrivateMethodTarget = { owner: string; name: string; index: number };
type TupleMembers = "End" | { More: { head: CheckedType; rest: TupleMembers } };
type RecordShape = { Record: { fields: { Named: NameType }[] } };
type TupleShape = { Tuple: { members: TupleMembers } };
type EnumShape = { Enum: { representation: string; variants: { Case: { name: string; payload: "Unit" | RecordShape | TupleShape } }[] } };
type CheckedType = string | RecordShape | { Resource: Target } | TupleShape | { ConcreteToken: Target } | EnumShape;
type NameType = { name: string; ty: CheckedType };
type Parameter = { Parameter: NameType & { slot: number } } | { Value: NameType & { slot: number } }
  | { Resource: Target & { name: string; slot: number } };
type Reference = { slot: number; ty: CheckedType };
type FactType = string | { record: { name: string; type: FactType }[] } | { utxo: string }
  | { tuple: FactType[] } | { token: string } | { abi: string } | { enum: { name: string; payload: FactType }[] };
type WitFunction = { Wit: { namespace: string; package: string; interface: string; name: string } };
type WasmExport = { artifact: string; export: string };
type HostSignature =
  | { Runtime: { function: WitFunction; parameters: CheckedType[]; result: CheckedType } }
  | { Type: { interface: string; name: string; ty: CheckedType } };
type HostImport = { Import: { local: string; signature: HostSignature } };
type LinkBinding = { Binding: { local: string; target: { Wasm: WasmExport }; parameters: CheckedType[]; result: CheckedType } };
type ImportTarget = { kind: "wit-function" | "wit-type"; interface: string; name: string }
  | (WasmExport & { kind: "wasm-export" });
type ImportFact = { local: string; target: ImportTarget } &
  ({ parameters: FactType[]; result: FactType } | { shape: FactType });
type Imports = {
  facts: ImportFact[];
  host: Map<string, ImportTarget>;
  wasm: Map<string, ImportTarget>;
  wholeBody: boolean;
};
type EffectIdentity = { Abi: { abi: string; name: string } };
type CheckedEffect = { effect: EffectIdentity; parameters: Parameter[]; result: CheckedType };
type Handler = CheckedEffect & { body: Body };
type CheckedHandler = { Clause: Handler } | { CapturingClause: Handler & { captures: unknown[] } };
type Expression =
  | "Unit"
  | { Integer: { ty: string; value: number | { $int: string } } }
  | { Boolean: { value: boolean } }
  | { Argument: Reference }
  | { Local: Reference }
  | { ValueArgument: Reference }
  | { ValueLocal: Reference }
  | { ResourceArgument: Target & { slot: number } }
  | { ResourceLocal: Target & { slot: number } }
  | { Record: { fields: Expression[]; ty: CheckedType } }
  | { Tuple: { members: Expression[]; ty: CheckedType } }
  | { TupleElement: { tuple: Expression; index: number; ty: CheckedType } }
  | { RecordField: { receiver: Expression; index: number; ty: CheckedType } }
  | { Variant: { fields: Expression[]; index: number; ty: CheckedType } }
  | { StorageRead: { field: string; ty: string } }
  | { Disclose: { value: Expression } }
  | { ResourceUpcast: { ty: CheckedType; value: Expression } }
  | { Emit: { event: EventDeclaration; arguments: Expression[] } }
  | { Raise: { effect: EffectIdentity; arguments: Expression[]; result: CheckedType } }
  | { HasAbi: { receiver: Expression; methods: string[] } }
  | { NarrowedAbi: { source: Expression; declaration: Declaration } }
  | { If: { condition: Expression; yes: Expression; no: Expression; result: CheckedType } }
  | { Binary: { op: string; ty: string; left: Expression; right: Expression } }
  | { Call: {
    callee: { Local: { declaration: Declaration | PrivateMethodDeclaration } }
      | { Coordinator: Target } | { Constructor: Target } | { TokenMint: Target }
      | { Host: { function: WitFunction } } | { Wasm: WasmExport };
    arguments: Expression[];
    result: CheckedType;
  } }
  | { MethodCall: {
    receiver: Expression;
    callee: { Method: { declaration: Declaration | AbiMethodDeclaration } } | { AbiMethod: { name: string } }
      | { TokenBurn: Target } | { TokenOperation: { operation: "Attach" | "Detach" } };
    arguments: Expression[];
    result: CheckedType;
  } };
type Body =
  | "Resume"
  | { Tail: { value: Expression } }
  | { Return: { value: Expression } }
  | { UnreachableSuffix: { terminal: Body; suffix: Body } }
  | { Let: NameType & { mutable: boolean; slot: number; value: Expression; next: Body } }
  | { LetValue: NameType & { mutable: boolean; slot: number; value: Expression; next: Body } }
  | { LetResource: Target & { name: string; slot: number; value: Expression; next: Body } }
  | { Assign: { slot: number; value: Expression; next: Body } }
  | { Discard: { value: Expression | "Error"; next: Body } }
  | { StorageWrite: { field: string; value: Expression; next: Body } }
  | { Yield: { abis: Declaration[]; next: Body } }
  | { If: { condition: Expression; yes: Body; no: Body } }
  | { MatchVariants: { subject: Expression; arms: VariantArm[] } }
  | { TryWith: { subject: Body; handlers: CheckedHandler[]; next: Body } }
  | { IfThen: { condition: Expression; yes: Body; no: Body; next: Body } }
  | { While: { condition: Expression; body: Body; next: Body } };
type VariantArm = { Case: { index: number; bindings: VariantBinding[]; body: Body } } | { Default: { body: Body } };
type VariantBinding = { Field: Reference & { index: number } }
  | { NestedVariant: { index: number; ty: CheckedType; tag: number; bindings: VariantBinding[] } };
type Routine = { name: string; parameters: Parameter[]; body: Body };
type ReturningRoutine = Routine & { result: CheckedType };
type AbiSignature = Omit<ReturningRoutine, "body">;
type UtxoPart = { Constructor: Routine } | { PublicMethod: { method: { Method: ReturningRoutine } } }
  | { PrivateMethod: { declaration: PrivateMethodDeclaration; method: { Method: ReturningRoutine } } }
  | { AbiImplementation: { abi: Declaration; methods: { Method: ReturningRoutine }[]; method_order: string[] } };
type TokenField = NameType & { indexed: boolean };
type TokenMember = ReturningRoutine & { kind: "Mint" | "Burn" | "Attach" | "Detach" };
type Definition =
  | { Helper: ReturningRoutine }
  | { Script: ReturningRoutine }
  | { Aggregate: { name: string; shape: CheckedType } }
  | { Abi: { name: string; methods: { Method: AbiSignature }[] } }
  | { Utxo: { name: string; fields: { Field: NameType }[]; parts: UtxoPart[] } }
  | { Token: { name: string; fields: { Field: TokenField }[]; members: { Member: TokenMember }[] } }
  | { HostImports: { imports: HostImport[] } }
  | { PathDependency: { path: string; target: string } }
  | { Test: { description: "Anonymous" | { Named: { value: string } }; body: Body } }
  | { Effect: CheckedEffect }
  | CheckedEvent<Parameter>;
type CheckedProgram = { Definitions: { definitions: (Definition | "Contract")[] } };
type CheckedGraph = { Modules: { modules: { Module: { id: string; program: CheckedProgram } }[] } };
type CheckedModule = { id: string; program: CheckedProgram };
type CheckedLinkedGraph = { Modules: { entries: string[]; modules: (
  { Module: CheckedModule } | { Linked: CheckedModule & { bindings: LinkBinding[] } } | { Wasm: { id: string } }
)[] } };
type AbiDeclarations = {
  names: Set<string>;
  module?: string;
  implementations?: Map<string, Map<string, string[]>>;
  publicMethods?: Map<string, Set<string>>;
  effects?: Map<string, CheckedEffect>;
  privateMethods?: Map<string, PrivateMethodTarget>;
};
type Scope = {
  parameters: Map<number, NameType>; locals: Map<number, NameType>;
  fields: Map<string, CheckedType>; abis: AbiDeclarations; exactIntegerTails: boolean;
  resourceDetails?: Map<string, { abi: string; name: string; module?: string }>;
  imports?: Imports;
  workspace?: boolean;
  pattern?: { depth: number; places: Map<number, { depth: number; path: number[]; type: FactType }> };
};
type ExpressionFact = { kind: string; type: FactType; [field: string]: unknown };
type BlockFacts = { statements: unknown[]; result: ExpressionFact; unreachable?: BlockFacts };
type Request = {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string; fixture_sources?: { $hex: string }[] };
};

const integerOperators = new Map([
  ["Add", "+"], ["Subtract", "-"], ["Multiply", "*"], ["Divide", "/"],
  ["BitAnd", "&"], ["BitXor", "^"], ["BitOr", "|"], ["ShiftLeft", "<<"], ["ShiftRight", ">>"],
]);
const comparisonOperators = new Map([["Less", "<"], ["Greater", ">"], ["GreaterEqual", ">="], ["Equal", "=="]]);
const unit = { kind: "unit", type: "unit" };

function resolvedType(ty: CheckedType): FactType {
  if (typeof ty !== "string" && "Record" in ty) {
    return { record: ty.Record.fields.map(({ Named: { name, ty } }) => ({ name, type: resolvedType(ty) })) };
  }
  if (typeof ty !== "string" && "Tuple" in ty) {
    const members: FactType[] = [];
    for (let list = ty.Tuple.members; list !== "End"; list = list.More.rest) members.push(resolvedType(list.More.head));
    return { tuple: members };
  }
  if (typeof ty !== "string" && "Enum" in ty) {
    if (!["Variant", "Option", "Result"].includes(ty.Enum.representation)) throw new Error("Expected a checked source enum");
    return { enum: ty.Enum.variants.map(({ Case }) => ({ name: Case.name, payload: resolvedType(Case.payload) })) };
  }
  if (typeof ty !== "string" && "Resource" in ty) return { utxo: resource(ty).name };
  if (typeof ty !== "string" && "ConcreteToken" in ty) return { token: resource(ty, "Token").name };
  if (typeof ty !== "string") throw new Error(`Unsupported checked type ${JSON.stringify(ty)}`);
  if (ty === "AnyUtxo") return "utxo";
  if (ty === "AnyToken") return "token";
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

function resource(ty: CheckedType, kind: "Utxo" | "Token" = "Utxo") {
  const target = typeof ty === "string" ? undefined
    : "Resource" in ty ? ty.Resource
    : "ConcreteToken" in ty ? ty.ConcreteToken : undefined;
  const declaration = target?.declaration.Declared;
  if (declaration?.kind !== kind) throw new Error(`Expected a concrete checked ${kind} type`);
  return declaration;
}

function resourceMember(
  { declaration: { Declared: target } }: Target, ty: CheckedType, kind: "Constructor" | "Method" | "TokenMint" | "TokenBurn",
  workspace = false,
) {
  const owner = resource(ty, kind === "TokenMint" || kind === "TokenBurn" ? "Token" : "Utxo");
  const [name, member, ...rest] = target.name.split("::");
  if (target.kind !== kind || target.module !== owner.module || name !== owner.name || !member || rest.length) {
    throw new Error(`Expected ${kind} in ${owner.name}, received ${target.name}`);
  }
  return { owner: owner.name, name: member, ...(workspace ? { module: owner.module } : {}) };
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
  if ("Integer" in term) return {
    kind: "integer", type: resolvedType(term.Integer.ty),
    ...(scope.resourceDetails ? { value: exactInteger(term.Integer.value) } : {}),
  };
  if ("Boolean" in term) return { kind: "boolean", type: "bool", value: term.Boolean.value };
  if ("Argument" in term || "ValueArgument" in term) {
    const { slot, ty } = "Argument" in term ? term.Argument : term.ValueArgument;
    return { kind: "parameter", name: binding(scope.parameters, slot).name, type: resolvedType(ty) };
  }
  if ("Local" in term || "ValueLocal" in term) {
    const { slot, ty } = "Local" in term ? term.Local : term.ValueLocal;
    const place = scope.pattern?.places.get(slot);
    if (place) {
      if (!sameType(place.type, resolvedType(ty))) throw new Error("Checked pattern reference changes its type");
      return { kind: "pattern-binding", ...place };
    }
    return { kind: "local", name: binding(scope.locals, slot).name, type: resolvedType(ty) };
  }
  if ("ResourceArgument" in term || "ResourceLocal" in term) {
    const isArgument = "ResourceArgument" in term;
    const { slot, declaration } = isArgument ? term.ResourceArgument : term.ResourceLocal;
    const { name, ty } = binding(isArgument ? scope.parameters : scope.locals, slot);
    const declared = resource({ Resource: { declaration } });
    const bound = resource(ty);
    if (bound.module !== declared.module || bound.name !== declared.name) {
      throw new Error("Checked resource reference differs from its binding");
    }
    return { kind: isArgument ? "parameter" : "local", name, type: resolvedType(ty) };
  }
  if ("Tuple" in term) {
    const type = resolvedType(term.Tuple.ty);
    return { kind: "tuple", type, members: term.Tuple.members.map(value => literalFact(value, scope)) };
  }
  if ("Record" in term) {
    const type = resolvedType(term.Record.ty);
    const fields = recordFields(type);
    if (term.Record.fields.length !== fields.length) throw new Error("Checked record width differs from its initializer");
    return { kind: "record", type, fields: term.Record.fields.map((value, index) => ({
      name: fields[index].name, value: literalFact(value, scope),
    })) };
  }
  if ("Variant" in term) {
    const { fields, index, ty } = term.Variant;
    const type = resolvedType(ty);
    const payload = variantPayload(type, index);
    const members = compoundMembers(payload);
    const observed = fields.map(field => expression(field, scope));
    if (members.length !== observed.length || members.some((member, i) => !sameType(member, observed[i].type))) {
      throw new Error("Checked variant argument types differ from its ordered payload");
    }
    return { kind: "variant", type, index, fields: observed };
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
  if ("ResourceUpcast" in term && scope.resourceDetails) {
    const { ty, value } = term.ResourceUpcast;
    return { kind: "upcast", type: resolvedType(ty), value: expression(value, scope) };
  }
  if ("Emit" in term) {
    const { event, arguments: args } = term.Emit;
    const declaration = scope.resourceDetails?.get(eventIdentityKey(event));
    if (!declaration) throw new Error("Expected a local ABI event declaration");
    return { kind: "emit", type: "unit", event: declaration, arguments: args.map(argument => expression(argument, scope)) };
  }
  if ("Raise" in term) {
    const { effect, arguments: args, result } = term.Raise;
    const declaration = resolvedEffect(effect, scope);
    const type = resolvedType(result);
    const arguments_ = args.map(argument => expression(argument, scope));
    const parameters = typedParameters(declaration.parameters.map(parameterTerm));
    if (parameters.length !== arguments_.length ||
      parameters.some((param, index) => !sameType(param.type, arguments_[index].type)) ||
      !sameType(resolvedType(declaration.result), type)) {
      throw new Error("Checked raise differs from its effect signature");
    }
    return { kind: "raise", type, effect: declaration.effect.Abi, arguments: arguments_ };
  }
  if ("HasAbi" in term) {
    const { receiver, methods } = term.HasAbi;
    return { kind: "has-abi", type: "bool", methods, receiver: expression(receiver, scope) };
  }
  if ("NarrowedAbi" in term) {
    const { source, declaration } = term.NarrowedAbi;
    const abi = abiName(declaration, scope.abis);
    return { kind: "narrowed-abi", type: { abi }, abi, receiver: expression(source, scope) };
  }
  if ("If" in term) {
    const { condition, yes, no, result } = term.If;
    const comparison = expression(condition, scope);
    if (result === "Bool" && comparison.kind === "binary" && comparison.operator === "==" &&
      typeof yes !== "string" && "Boolean" in yes && !yes.Boolean.value &&
      typeof no !== "string" && "Boolean" in no && no.Boolean.value) {
      return { ...comparison, operator: "!=" };
    }
    throw new Error("Expected a Boolean inequality lowered from a checked equality");
  }
  if ("Binary" in term) {
    const { op, ty, left, right } = term.Binary;
    const integer = integerOperators.get(op);
    const operator = integer ?? comparisonOperators.get(op);
    if (!operator) throw new Error(`Unsupported binary operator ${op}`);
    const operand = integer ? expression : literalFact;
    const leftFact = operand(left, scope);
    return {
      kind: "binary",
      type: integer ? resolvedType(ty) : "bool",
      operator,
      operandType: leftFact.type,
      left: leftFact,
      right: operand(right, scope),
    };
  }
  if ("Call" in term) {
    const { arguments: args, callee, result } = term.Call;
    if ("Host" in callee || "Wasm" in callee) {
      const target = "Host" in callee
        ? scope.imports?.host.get(canonicalJson(callee.Host.function))
        : scope.imports?.wasm.get(canonicalJson(callee.Wasm));
      if (!target) throw new Error("Call has no resolved checked import");
      return { kind: "import-call", target, type: resolvedType(result), arguments: args.map(arg => expression(arg, scope)) };
    }
    if ("Constructor" in callee) {
      const target = resourceMember(callee.Constructor, result, "Constructor", scope.workspace);
      return { kind: "construct", target, type: resolvedType(result), arguments: args.map((arg) => literalFact(arg, scope)) };
    }
    if ("TokenMint" in callee) {
      const target = resourceMember(callee.TokenMint, result, "TokenMint");
      return { kind: "token-mint", target, type: resolvedType(result), arguments: args.map(arg => literalFact(arg, scope)) };
    }
    const callable = "Coordinator" in callee ? callee.Coordinator : callee.Local;
    if ("UtxoHelper" in callable.declaration) {
      const target = scope.abis.privateMethods?.get(canonicalJson(callable.declaration));
      if (!target) throw new Error("Call has no resolved private UTXO method");
      return { kind: "private-call", target, type: resolvedType(result), arguments: args.map(arg => expression(arg, scope)) };
    }
    const declaration = callable.declaration.Declared;
    if (scope.workspace) {
      if (declaration.kind !== "Coordinator" && (declaration.kind !== "Helper" || "Coordinator" in callee)) {
        throw new Error("Expected a resolved workspace routine");
      }
      const { module, kind, name } = declaration;
      return { kind: "call", name, target: { module, kind, name }, type: resolvedType(result),
        arguments: args.map(arg => expression(arg, scope)) };
    }
    if ("Coordinator" in callee) throw new Error("Expected a local checked helper or coordination callee");
    if (!(declaration?.kind === "Helper" ||
      (scope.resourceDetails && declaration?.kind === "Coordinator" && declaration.module === scope.abis.module))) {
      throw new Error("Expected a local checked helper or coordination callee");
    }
    return { kind: "call", name: declaration.name, type: resolvedType(result), arguments: args.map((arg) => expression(arg, scope)) };
  }
  if ("MethodCall" in term) {
    const { receiver, callee, arguments: args, result } = term.MethodCall;
    if ("AbiMethod" in callee) {
      if (typeof receiver === "string" || !("NarrowedAbi" in receiver)) throw new Error("Expected an ABI-narrowed receiver");
      const abi = abiName(receiver.NarrowedAbi.declaration, scope.abis);
      return { kind: "abi-method", type: resolvedType(result), target: { abi, owner: null, name: callee.AbiMethod.name },
        receiver: expression(receiver, scope), arguments: args.map(arg => expression(arg, scope)) };
    }
    if ("TokenOperation" in callee) {
      return {
        kind: "token-operation", operation: callee.TokenOperation.operation.toLowerCase(), type: resolvedType(result),
        receiver: expression(receiver, scope), arguments: args.map(arg => expression(arg, scope)),
      };
    }
    if ("TokenBurn" in callee) {
      if (typeof receiver === "string" || !("ValueLocal" in receiver)) throw new Error("Expected a checked token local");
      const target = resourceMember(callee.TokenBurn, receiver.ValueLocal.ty, "TokenBurn");
      return { kind: "token-burn", target, type: resolvedType(result), receiver: expression(receiver, scope),
        arguments: args.map(arg => literalFact(arg, scope)) };
    }
    if (typeof receiver === "string") throw new Error("Expected a checked concrete UTXO receiver");
    const constructed = "Call" in receiver && "Constructor" in receiver.Call.callee;
    const ownerType = "ResourceLocal" in receiver ? { Resource: { declaration: receiver.ResourceLocal.declaration } }
      : "ResourceArgument" in receiver ? { Resource: { declaration: receiver.ResourceArgument.declaration } }
      : constructed ? receiver.Call.result : undefined;
    if (ownerType === undefined) throw new Error("Expected a checked concrete UTXO receiver");
    const { declaration } = callee.Method;
    if ("UtxoAbiMethod" in declaration) {
      const { owner: { Declared }, abi, name } = declaration.UtxoAbiMethod;
      const receiverOwner = resource(ownerType);
      if (Declared.kind !== "Utxo" || Declared.module !== receiverOwner.module || Declared.name !== receiverOwner.name) {
        throw new Error("Checked ABI method target differs from its receiver owner");
      }
      const target = { owner: Declared.name, name, abi: abiName(abi, scope.abis),
        ...(scope.workspace ? { module: Declared.module } : {}) };
      return { kind: "abi-method", type: resolvedType(result), target,
        receiver: expression(receiver, scope), arguments: args.map(arg => expression(arg, scope)) };
    }
    const target = resourceMember({ declaration }, ownerType, "Method", scope.workspace);
    if (scope.abis.publicMethods) {
      const isPublic = scope.abis.publicMethods.get(target.owner)?.has(target.name);
      const abis = scope.abis.implementations?.get(target.owner)?.get(target.name) ?? [];
      if (!isPublic && abis.length === 1) {
        return { kind: "abi-method", type: resolvedType(result), target: { ...target, abi: abis[0] },
          receiver: expression(receiver, scope), arguments: args.map(arg => expression(arg, scope)) };
      }
      if (!isPublic || abis.length) throw new Error("Expected an unambiguous method on the checked UTXO owner");
    } else if (!constructed) {
      throw new Error("Expected a method on a directly constructed UTXO");
    }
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

type PatternPath = { path: number[]; type: FactType };
type PatternTest = { path: number[]; literal: ExpressionFact } | { path: number[]; variant: number };
type MatchArm = { tests: PatternTest[]; bindings: PatternPath[]; body: BlockFacts };

function sameType(left: FactType, right: FactType) {
  return canonicalJson(left) === canonicalJson(right);
}

function variantPayload(type: FactType, index: number): FactType {
  if (typeof type === "string" || !("enum" in type) || !type.enum[index]) throw new Error("Invalid checked variant index");
  return type.enum[index].payload;
}

function compoundMembers(type: FactType): FactType[] {
  if (type === "unit") return [];
  if (typeof type !== "string" && "tuple" in type) return type.tuple;
  if (typeof type !== "string" && "record" in type) return type.record.map(field => field.type);
  throw new Error("Expected a checked product or variant payload");
}

function patternProjection(term: Expression, subjectSlot: number, subjectType: FactType): PatternPath | undefined {
  if (typeof term === "string") return undefined;
  if ("Local" in term || "ValueLocal" in term) {
    const { slot, ty } = "Local" in term ? term.Local : term.ValueLocal;
    if (slot !== subjectSlot) return undefined;
    if (!sameType(resolvedType(ty), subjectType)) throw new Error("Checked pattern subject changes its type");
    return { path: [], type: subjectType };
  }
  if (!("TupleElement" in term || "RecordField" in term)) return undefined;
  const tuple = "TupleElement" in term;
  const { index, ty } = tuple ? term.TupleElement : term.RecordField;
  const parent = patternProjection(tuple ? term.TupleElement.tuple : term.RecordField.receiver, subjectSlot, subjectType);
  if (!parent) return undefined;
  if (typeof parent.type === "string" || !(tuple ? "tuple" in parent.type : "record" in parent.type)) {
    throw new Error("Checked pattern projection uses a different product shape");
  }
  const type = compoundMembers(parent.type)[index];
  if (type === undefined || !sameType(type, resolvedType(ty))) throw new Error("Invalid checked pattern projection");
  return { path: [...parent.path, index], type };
}

function patternScope(outer: Scope) {
  const pattern = { depth: (outer.pattern?.depth ?? 0) + 1, places: new Map(outer.pattern?.places) };
  return { ...outer, pattern };
}

function installPatternBinding(slot: number, place: PatternPath, scope: ReturnType<typeof patternScope>, bindings: PatternPath[]) {
  if (scope.locals.has(slot) || scope.pattern.places.has(slot)) throw new Error("Checked pattern overwrites a live binding");
  scope.pattern.places.set(slot, { ...place, depth: scope.pattern.depth });
  bindings.push(place);
}

function wholeMatch(subject: ExpressionFact, arms: MatchArm[]): ExpressionFact {
  const first = arms[0];
  if (!first) throw new Error("Expected an ordered checked match alternative");
  const reachableResults = arms.flatMap(({ body }) => {
    const terminal = body.statements.at(-1) as { kind?: string } | undefined;
    return terminal?.kind === "return" || terminal?.kind === "trap" ? [] : [body.result.type];
  });
  const type = reachableResults[0] ?? first.body.result.type;
  if (reachableResults.some(result => !sameType(result, type))) throw new Error("Checked match arm result types differ");
  return { kind: "match", type, subject, arms };
}

function variantMatch(subject: ExpressionFact, arms: VariantArm[], outer: Scope): ExpressionFact {
  return wholeMatch(subject, arms.map(arm => {
    const scope = patternScope(outer);
    const tests: PatternTest[] = [];
    const bindings: PatternPath[] = [];
    function payloadBindings(fields: VariantBinding[], type: FactType, parent: number[]) {
      const members = compoundMembers(type);
      for (const binding of fields) {
        const { index, ty } = "Field" in binding ? binding.Field : binding.NestedVariant;
        const type = members[index];
        if (type === undefined || !sameType(type, resolvedType(ty))) throw new Error("Invalid checked variant field");
        const path = [...parent, index];
        if ("Field" in binding) installPatternBinding(binding.Field.slot, { path, type }, scope, bindings);
        else {
          const { tag, bindings } = binding.NestedVariant;
          tests.push({ path, variant: tag });
          payloadBindings(bindings, variantPayload(type, tag), path);
        }
      }
    }
    if ("Default" in arm) return { tests, bindings, body: block(arm.Default.body, scope) };
    const { index, bindings: fields, body: branch } = arm.Case;
    tests.push({ path: [], variant: index });
    payloadBindings(fields, variantPayload(subject.type, index), []);
    return { tests, bindings, body: block(branch, scope) };
  }));
}

function loweredMatch(slot: number, subject: ExpressionFact, body: Body, outer: Scope): ExpressionFact {
  if (typeof body !== "string" && "MatchVariants" in body) {
    const { subject: value, arms } = body.MatchVariants;
    const local = patternProjection(value, slot, subject.type);
    if (!local || local.path.length) throw new Error("Checked variant match does not use its captured subject");
    return variantMatch(subject, arms, outer);
  }
  function alternative(onlyIf: PatternTest[], body: Body): MatchArm {
    const scope = patternScope(outer);
    const bindings: PatternPath[] = [];
    let current = body;
    while (typeof current !== "string" && "Assign" in current) {
      const assignment = current.Assign;
      const place = patternProjection(assignment.value, slot, subject.type);
      if (!place) break;
      if (assignment.slot === slot) throw new Error("Checked pattern overwrites its captured subject");
      installPatternBinding(assignment.slot, place, scope, bindings);
      current = assignment.next;
    }
    return { tests: onlyIf, bindings, body: block(current, scope) };
  }
  const arms: MatchArm[] = [];
  let remaining = body;
  while (typeof remaining !== "string" && "If" in remaining) {
    const { condition, yes, no } = remaining.If;
    if (typeof condition === "string" || !("Binary" in condition)) break;
    const { op, ty, left, right } = condition.Binary;
    if (op !== "Equal" || typeof right === "string" || !("Integer" in right || "Boolean" in right)) break;
    const place = patternProjection(left, slot, subject.type);
    if (!place) break;
    const literal = literalFact(right, outer);
    if (!sameType(place.type, literal.type) || resolvedType(ty) !== "bool") {
      throw new Error("Checked pattern test changes the projected type");
    }
    arms.push(alternative([{ path: place.path, literal }], yes));
    remaining = no;
  }
  const fallback = alternative([], remaining);
  if (!arms.length && !fallback.bindings.length) throw new Error("Checked subject has no typed pattern tests or projections");
  arms.push(fallback);
  return wholeMatch(subject, arms);
}

function resolvedEffect(identity: EffectIdentity, scope: Scope): CheckedEffect {
  const declaration = scope.abis.effects?.get(canonicalJson(identity));
  if (!declaration) throw new Error(`Effect identity is absent from the checked module: ${canonicalJson(identity)}`);
  return declaration;
}

function handlerFact(term: CheckedHandler, outer: Scope) {
  const clause = "Clause" in term ? term.Clause : term.CapturingClause;
  if ("CapturingClause" in term && term.CapturingClause.captures.length !== 0) {
    throw new Error(`Checked handler captures are outside this whole-body projection: ${canonicalJson(term.CapturingClause.captures)}`);
  }
  const signature = resolvedEffect(clause.effect, outer);
  const formalTypes = signature.parameters.map(parameter => resolvedType(parameterTerm(parameter).ty));
  const parameters = new Map<number, NameType>();
  const actuals = clause.parameters.map((parameter, index) => {
    const formal = parameterTerm(parameter);
    const type = resolvedType(formal.ty);
    if (formal.slot !== index || formalTypes[index] === undefined || !sameType(formalTypes[index], type)) {
      throw new Error("Checked handler binder differs from its effect signature");
    }
    parameters.set(formal.slot, formal);
    return { name: formal.name, type };
  });
  const result = resolvedType(clause.result);
  if (actuals.length !== formalTypes.length || !sameType(result, resolvedType(signature.result))) {
    throw new Error("Checked handler differs from its effect signature");
  }
  const scope = { ...outer, parameters, locals: new Map(), fields: new Map(), pattern: undefined };
  return { effect: signature.effect.Abi, parameters: actuals, result, captures: [], body: block(clause.body, scope) };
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
    if ("UnreachableSuffix" in current) {
      const { terminal, suffix } = current.UnreachableSuffix;
      if (scope.workspace || scope.imports?.wholeBody) {
        const prefix = block(terminal, scope);
        statements.push(...prefix.statements);
        return { statements, result: prefix.result, unreachable: block(suffix, scope) };
      }
      current = terminal;
      continue;
    }
    if ("Tail" in current) {
      const project = scope.exactIntegerTails ? literalFact : expression;
      return { statements, result: project(current.Tail.value, scope) };
    }
    if ("Return" in current) {
      statements.push({ kind: "return", value: literalFact(current.Return.value, scope) });
      return { statements, result: unit };
    }
    if ("Let" in current || "LetValue" in current) {
      const { name, slot, ty, mutable, value, next } = "Let" in current ? current.Let : current.LetValue;
      statements.push({ kind: "bind", name, type: resolvedType(ty), mutable, value: expression(value, scope) });
      scope.locals.set(slot, { name, ty });
      current = next;
    } else if ("LetResource" in current) {
      const { name, slot, declaration, value, next } = current.LetResource;
      const ty = { Resource: { declaration } };
      statements.push({ kind: "bind", name, type: resolvedType(ty), mutable: false, value: expression(value, scope) });
      scope.locals.set(slot, { name, ty });
      current = next;
    } else if ("Assign" in current) {
      const { slot, value, next } = current.Assign;
      if (scope.pattern?.places.has(slot)) throw new Error("Checked assignment writes a pattern binding");
      if (!scope.locals.has(slot)) {
        const subject = expression(value, scope);
        const result = (scope.workspace || scope.imports?.wholeBody) ? loweredMatch(slot, subject, next, scope) : scalarMatch(slot, subject, next, scope);
        return { statements, result };
      }
      const { name, ty } = binding(scope.locals, slot);
      statements.push({ kind: "assign", name, type: resolvedType(ty), value: expression(value, scope) });
      current = next;
    } else if ("Discard" in current) {
      const { value, next } = current.Discard;
      if (value === "Error") {
        if ((scope.workspace || scope.imports?.wholeBody) && (typeof next === "string" || !("Tail" in next) || next.Tail.value !== "Unit")) {
          throw new Error("Checked statements after trap are outside the whole-body normalization");
        }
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
    } else if ("TryWith" in current && (scope.workspace || scope.imports?.wholeBody)) {
      const { subject, handlers, next } = current.TryWith;
      statements.push({ kind: "try-with", subject: block(subject, scope), handlers: handlers.map(handler => handlerFact(handler, scope)) });
      current = next;
    } else if ("MatchVariants" in current && (scope.workspace || scope.imports?.wholeBody)) {
      const { subject, arms } = current.MatchVariants;
      return { statements, result: variantMatch(expression(subject, scope), arms, scope) };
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
  if ("Parameter" in parameter) return parameter.Parameter;
  if ("Value" in parameter) return parameter.Value;
  const { name, slot, declaration } = parameter.Resource;
  return { name, slot, ty: { Resource: { declaration } } };
}

function typedParameters(parameters: NameType[]) {
  return parameters.map(({ name, ty }) => ({ name, type: resolvedType(ty) }));
}

function routine(
  routine: Routine, fields: Scope["fields"], abis: AbiDeclarations,
  exactIntegerTails = false, resourceDetails?: Scope["resourceDetails"], imports?: Imports, workspace = false,
) {
  const parameters = new Map(routine.parameters.map(parameterTerm).map(param => [param.slot, param]));
  return {
    name: routine.name,
    parameters: typedParameters([...parameters.values()]),
    body: block(routine.body, { parameters, locals: new Map(), fields, abis, exactIntegerTails, resourceDetails, imports, workspace }),
  };
}

function krsFacts(program: CheckedProgram, module?: string, names?: readonly string[], imports?: Imports, workspace = false) {
  const wholeBody = workspace || imports?.wholeBody;
  const definitions = program.Definitions.definitions.filter(definition => definition !== "Contract");
  if (!definitions.length) throw new Error("Expected a checked helper or UTXO");
  const abis: AbiDeclarations = {
    names: new Set(definitions.flatMap(definition => "Abi" in definition ? [definition.Abi.name] : [])), module,
  };
  if (wholeBody) {
    abis.effects = new Map();
    abis.privateMethods = new Map();
    for (const definition of definitions) {
      if ("Utxo" in definition) {
        const { name: owner, parts } = definition.Utxo;
        let privateIndex = 0;
        for (const part of parts) {
          if (!("PrivateMethod" in part)) continue;
          const { declaration, method } = part.PrivateMethod;
          const { owner: { Declared: declared }, index } = declaration.UtxoHelper;
          const key = canonicalJson(declaration);
          if (declared.kind !== "Utxo" || declared.module !== module || declared.name !== owner ||
              index !== privateIndex++ || abis.privateMethods.has(key)) {
            throw new Error("Invalid checked private UTXO method identity");
          }
          abis.privateMethods.set(key, { owner, name: method.Method.name, index });
        }
      }
      if (!("Effect" in definition)) continue;
      const { Effect: effect } = definition;
      const key = canonicalJson(effect.effect);
      if (!effect.effect.Abi || abis.effects.has(key)) throw new Error(`Unexpected checked effect identity ${key}`);
      abis.effects.set(key, effect);
    }
  }
  if (imports) {
    abis.implementations = new Map();
    abis.publicMethods = new Map();
    for (const definition of definitions) {
      if (!("Utxo" in definition)) continue;
      const methods = new Map<string, string[]>();
      const publicMethods = new Set<string>();
      for (const part of definition.Utxo.parts) {
        if ("PublicMethod" in part) publicMethods.add(part.PublicMethod.method.Method.name);
        if (!("AbiImplementation" in part)) continue;
        const abi = abiName(part.AbiImplementation.abi, abis);
        for (const { Method: { name } } of part.AbiImplementation.methods) {
          methods.set(name, [...methods.get(name) ?? [], abi]);
        }
      }
      abis.implementations.set(definition.Utxo.name, methods);
      abis.publicMethods.set(definition.Utxo.name, publicMethods);
    }
  }
  const events: Scope["resourceDetails"] = names || wholeBody ? new Map() : undefined;
  if (events) {
    for (const definition of definitions) {
      if (!("Event" in definition)) continue;
      const declaration = definition.Event.declaration;
      const event = eventIdentity(declaration);
      if (event.module !== module || !abis.names.has(event.abi)) throw new Error("Expected a local ABI event");
      events.set(eventIdentityKey(declaration), { abi: event.abi, name: event.name, ...(workspace ? { module } : {}) });
    }
  }
  const selected = workspace ? definitions.filter(definition =>
    "Helper" in definition || "Script" in definition || "Utxo" in definition || "Test" in definition)
    : names ? names.map(name => {
    const matches = definitions.filter(definition =>
      ("Utxo" in definition && definition.Utxo.name === name) || ("Token" in definition && definition.Token.name === name) ||
      ("Helper" in definition && definition.Helper.name === name) || ("Script" in definition && definition.Script.name === name));
    if (matches.length !== 1) throw new Error(`Expected one selected checked definition ${name}`);
    return matches[0];
  }) : wholeBody ? definitions.filter(def => !("Event" in def || "PathDependency" in def || "HostImports" in def)) : definitions;
  let testOrdinal = 0;
  const methodFacts = (method: ReturningRoutine, fields: Scope["fields"]) =>
    ({ ...routine(method, fields, abis, events !== undefined, events, imports, workspace), result: resolvedType(method.result) });
  return selected.map((definition) => {
    if ("Helper" in definition) return methodFacts(definition.Helper, new Map());
    if ("Script" in definition) {
      return { kind: "script", ...methodFacts(definition.Script, new Map()) };
    }
    if ("Test" in definition && wholeBody) {
      const { description, body } = definition.Test;
      const observed = block(body, {
        parameters: new Map(), locals: new Map(), fields: new Map(), abis,
        exactIntegerTails: true, resourceDetails: events, imports, workspace,
      });
      return {
        kind: "test", ordinal: testOrdinal++, description: description === "Anonymous" ? null : description.Named.value,
        body: observed,
      };
    }
    if ("Effect" in definition && wholeBody) {
      const { effect, parameters, result } = definition.Effect;
      return { kind: "effect", effect: effect.Abi, parameters: typedParameters(parameters.map(parameterTerm)), result: resolvedType(result) };
    }
    if ("Aggregate" in definition) {
      const { name, shape } = definition.Aggregate;
      if (typeof shape !== "string" && "Enum" in shape && wholeBody) {
        const type = resolvedType(shape);
        if (typeof type === "string" || !("enum" in type)) throw new Error("Expected a checked enum declaration");
        return { kind: "enum", name, variants: type.enum };
      }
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
      const privateMethods = [];
      const implementations = [];
      for (const part of parts) {
        if ("Constructor" in part) constructors.push(routine(part.Constructor, storage, abis, events !== undefined, events, imports, workspace));
        else if ("PublicMethod" in part) {
          publicMethods.push(methodFacts(part.PublicMethod.method.Method, storage));
        } else if ("PrivateMethod" in part && wholeBody) {
          const { declaration, method } = part.PrivateMethod;
          privateMethods.push({ ...methodFacts(method.Method, storage), index: declaration.UtxoHelper.index });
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
        ...(privateMethods.length ? { privateMethods } : {}),
        ...(implementations.length ? { implementations } : {}),
      };
    }
    if ("Token" in definition && events) {
      const { name, fields, members } = definition.Token;
      const storage = new Map(fields.map(({ Field }) => [Field.name, Field.ty]));
      return {
        kind: "token",
        name,
        fields: fields.map(({ Field }) => ({ name: Field.name, type: resolvedType(Field.ty), indexed: Field.indexed })),
        members: members.map(({ Member }) => ({ kind: Member.kind.toLowerCase(), ...methodFacts(Member, storage) })),
      };
    }
    throw new Error(`Unsupported checked declaration ${JSON.stringify(definition)}`);
  });
}

export function checkedSourceFacts(program: unknown) {
  return krsFacts(program as CheckedProgram);
}

export function checkedResourceFacts(graph: unknown, module: string, names: readonly string[]) {
  const [entry, ...rest] = (graph as CheckedGraph).Modules.modules;
  if (!entry || rest.length || entry.Module.id !== module) throw new Error("Expected one checked source module");
  return krsFacts(entry.Module.program, entry.Module.id, names);
}

export function checkedWorkspaceBodyFacts(graph: unknown) {
  const { entries, modules } = (graph as CheckedLinkedGraph).Modules;
  return {
    entries,
    modules: modules.map(item => {
      if ("Wasm" in item) throw new Error("Expected a checked source workspace");
      const { id, program } = "Module" in item ? item.Module : item.Linked;
      return { id, bodies: krsFacts(program, id, undefined, undefined, true) };
    }),
  };
}

function sourceSpelling(name: string, type = false) {
  const [first, ...rest] = name.split("-");
  const capitalized = (word: string) => word[0].toUpperCase() + word.slice(1);
  return [type ? capitalized(first) : first, ...rest.map(capitalized)].join("");
}

export function checkedLinkedFacts(graph: unknown, module: string, names?: readonly string[]) {
  const { entries, modules } = (graph as CheckedLinkedGraph).Modules;
  if (entries.length !== 1 || entries[0] !== module) throw new Error("Expected one checked source entry");
  const [entry, ...rest] = modules.flatMap(item => "Module" in item ? [{ ...item.Module, bindings: [] }]
    : "Linked" in item ? [item.Linked] : []);
  if (!entry || rest.length || entry.id !== module) throw new Error("Expected the selected checked module and its Wasm dependencies");
  const imports: Imports = { facts: [], host: new Map(), wasm: new Map(), wholeBody: names === undefined };
  for (const definition of entry.program.Definitions.definitions) {
    if (!definition || typeof definition !== "object" || !("HostImports" in definition)) continue;
    for (const { Import: { local, signature } } of definition.HostImports.imports) {
      if ("Runtime" in signature) {
        const { function: fn, parameters, result } = signature.Runtime;
        const { namespace, package: packageName, interface: interfaceName, name } = fn.Wit;
        const target = { kind: "wit-function", interface: `${namespace}:${packageName}/${interfaceName}`,
          name: sourceSpelling(name) } as const;
        imports.host.set(canonicalJson(fn), target);
        imports.facts.push({ local, target, parameters: parameters.map(resolvedType), result: resolvedType(result) });
      } else {
        const { interface: interfaceName, name, ty } = signature.Type;
        const target = { kind: "wit-type", interface: interfaceName, name: sourceSpelling(name, true) } as const;
        imports.facts.push({ local, target, shape: resolvedType(ty) });
      }
    }
  }
  for (const { Binding: { local, target: { Wasm }, parameters, result } } of entry.bindings) {
    if (!modules.some(item => "Wasm" in item && item.Wasm.id === Wasm.artifact)) {
      throw new Error("Import does not identify a checked Wasm dependency");
    }
    const target = { kind: "wasm-export", ...Wasm } as const;
    imports.wasm.set(canonicalJson(Wasm), target);
    imports.facts.push({ local, target, parameters: parameters.map(resolvedType), result: resolvedType(result) });
  }
  return { imports: imports.facts, definitions: krsFacts(entry.program, module, names, imports) };
}

export function checkedWholeBodyFacts(graph: unknown, module: string) {
  return { module, ...checkedLinkedFacts(graph, module) };
}

export function checkedRoutineFacts(graph: unknown, module: string, name: string) {
  const [entry, ...rest] = (graph as CheckedGraph).Modules.modules;
  if (rest.length || entry.Module.id !== module) throw new Error("Expected one checked source module");
  const matches = entry.Module.program.Definitions.definitions.flatMap(definition => {
    if (definition === "Contract") return [];
    if ("Helper" in definition && definition.Helper.name === name) return [{ checked: definition.Helper }];
    if ("Script" in definition && definition.Script.name === name) return [{ checked: definition.Script, kind: "script" }];
    return [];
  });
  const [selected, ...others] = matches;
  if (!selected || others.length) throw new Error("Expected one selected checked routine");
  const { checked, kind } = selected;
  const facts = { ...routine(checked, new Map(), { names: new Set(), module }, true), result: resolvedType(checked.result) };
  return kind === undefined ? facts : { ...facts, kind };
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
    return checkedSourceFacts(end.cells.typed_program);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

export function canonicalJson(value: unknown): string {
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

if (import.meta.main) {
  try {
    const raw = await Bun.stdin.text();
    const source = await sourceFor(raw);
    const facts = Bun.argv[2] === "--prepared" ? preparedFacts(JSON.parse(raw) as Request, source) : await observe(source);
    // The shared source-input facet exposes one string cell for peer observations.
    console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
  } catch (error) {
    console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
  }
}
