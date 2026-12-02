import { deepStrictEqual, equal, ok } from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

const workspace = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(workspace, "../..");
const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const entries = new Set([
  "effect_raise.star", "effect_raise_params.star", "effect_outer_handler.star", "effect_early_return.star", "effect_recursion.star",
]);

type Scalar = "Unit" | "Bool" | "U8" | "U16" | "U32" | "U64" | "I8" | "I16" | "I32" | "I64";
type Identity = { Abi: { abi: string; name: string } };
type Declaration = { Declared: { module: string; kind: "Abi"; name: string } };
type Parameter = { Parameter: { name: string; slot: number; ty: Scalar } };
type Expr = Scalar | {
  Integer?: { ty: Scalar };
  Argument?: { ty: Scalar };
  Local?: { ty: Scalar };
  Binary?: { ty: Scalar; left: Expr; right: Expr };
  Raise?: { effect: Identity; arguments: Expr[]; result: Scalar };
  Emit?: { arguments: Expr[] };
  Call?: { arguments: Expr[]; result: Scalar };
  MethodCall?: { receiver: Expr; arguments: Expr[]; result: Scalar };
  ResourceLocal?: unknown;
};
type Clause = { effect: Identity; parameters: Parameter[]; result: Scalar; body: Body };
type Body = {
  TryWith?: { subject: Body; handlers: { Clause: Clause }[]; next: Body };
  Discard?: { value: Expr; next: Body };
  LetResource?: { value: Expr; next: Body };
  Tail?: { value: Expr };
  Return?: { value: Expr };
};
type Routine = { name: string; body: Body };
type Definition = {
  Effect?: { effect: Identity; parameters: Parameter[]; result: Scalar };
  Abi?: unknown;
  Script?: Routine;
  Helper?: Routine;
  Test?: { body: Body };
  Utxo?: { name: string; parts: {
    AbiImplementation?: { abi: Declaration; methods: { Method: Routine }[] };
    Constructor?: unknown;
  }[] };
};
type Program = { Modules: { modules: { Module?: { id: string; program: {
  Definitions: { definitions: Definition[] };
} } }[] } };
type Fact = Record<string, unknown>;

function scalar(type: Scalar) {
  ok(/^(?:Unit|Bool|[UI](?:8|16|32|64))$/.test(type), `Unexpected checked scalar ${type}`);
  return type.toLowerCase();
}
function parameterTypes(parameters: Parameter[]) {
  return parameters.map(({ Parameter: { name, slot, ty } }, position) => {
    equal(slot, position);
    return { name, type: scalar(ty) };
  });
}

function expressionType(expression: Expr): string {
  if (typeof expression === "string") return scalar(expression);
  const stored = expression.Integer ?? expression.Argument ?? expression.Local ?? expression.Binary;
  if (stored) return scalar(stored.ty);
  const call = expression.Raise ?? expression.Call ?? expression.MethodCall;
  if (call) return scalar(call.result);
  if (expression.Emit) return "unit";
  throw new Error(`Expected a scalar expression: ${JSON.stringify(expression)}`);
}

function observeKrs(program: Program, entry: string) {
  const [node, ...rest] = program.Modules.modules;
  equal(rest.length, 0);
  equal(node.Module?.id, entry);
  const definitions = node.Module!.program.Definitions.definitions;
  const declarations = definitions.flatMap(({ Effect }) => Effect ? [{
    effect: Effect.effect.Abi, result: scalar(Effect.result), parameters: parameterTypes(Effect.parameters),
  }] : []);
  function resolved(effect: Identity) {
    const { abi, name } = effect.Abi;
    ok(declarations.some(declaration => declaration.effect.abi === abi && declaration.effect.name === name),
      `Unregistered effect declaration ${abi}:${name}`);
    return effect.Abi;
  }
  function expression(expr: Expr): Fact[] {
    if (typeof expr === "string" || expr.Integer || expr.Argument || expr.Local || expr.ResourceLocal) return [];
    if (expr.Raise) {
      const { effect, arguments: args, result } = expr.Raise;
      return [...args.flatMap(expression), { kind: "raise", effect: resolved(effect), arguments: args.map(expressionType), result: scalar(result) }];
    }
    const call = expr.Emit ?? expr.Call;
    if (call) return call.arguments.flatMap(expression);
    if (expr.MethodCall) return [...expression(expr.MethodCall.receiver), ...expr.MethodCall.arguments.flatMap(expression)];
    if (expr.Binary) return [...expression(expr.Binary.left), ...expression(expr.Binary.right)];
    throw new Error(`Unexpected expression in scoped checked effect input: ${JSON.stringify(expr)}`);
  }
  function bodyResult(body: Body): string {
    if (body.Tail) return expressionType(body.Tail.value);
    const next = body.Discard?.next ?? body.LetResource?.next ?? body.TryWith?.next;
    if (next) return bodyResult(next);
    throw new Error(`Expected an ordinary handler tail: ${JSON.stringify(body)}`);
  }
  function bodyFacts(body: Body): Fact[] {
    if (body.TryWith) {
      const { subject, handlers, next } = body.TryWith;
      return [{ kind: "try", subject: bodyFacts(subject), handlers: handlers.map(({ Clause }) => ({
        effect: resolved(Clause.effect), bindings: parameterTypes(Clause.parameters),
        result: scalar(Clause.result), body_result: bodyResult(Clause.body), body: bodyFacts(Clause.body),
      })) }, ...bodyFacts(next)];
    }
    if (body.Tail) return expression(body.Tail.value);
    if (body.Return) {
      return [...expression(body.Return.value), { kind: "return", result: expressionType(body.Return.value) }];
    }
    const statement = body.Discard ?? body.LetResource;
    if (statement) return [...expression(statement.value), ...bodyFacts(statement.next)];
    throw new Error(`Unexpected statement in scoped checked effect input: ${JSON.stringify(body)}`);
  }
  const owners: Fact[] = [];
  let testIndex = 0;
  for (const definition of definitions) {
    const routine = definition.Helper ?? definition.Script;
    if (routine) {
      owners.push({ role: definition.Helper ? "helper" : "script", name: routine.name, body: bodyFacts(routine.body) });
    } else if (definition.Test) {
      owners.push({ role: "test", index: testIndex++, body: bodyFacts(definition.Test.body) });
    } else if (definition.Utxo) {
      const { name, parts } = definition.Utxo;
      for (const { AbiImplementation } of parts) {
        if (!AbiImplementation) continue;
        for (const { Method } of AbiImplementation.methods) {
          owners.push({ role: "utxo-method", abi: AbiImplementation.abi.Declared.name, utxo: name, name: Method.name, body: bodyFacts(Method.body) });
        }
      }
    } else {
      ok(["Abi", "Effect", "Event"].includes(Object.keys(definition)[0]), "Unexpected checked definition");
    }
  }
  return { declarations, owners };
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: { source: { $hex: string }; entry_path: string };
};
equal(protocol, "kink-implementation/6");
const entry = inputs.entry_path;
ok(entries.has(entry));
const source = Bun.spawnSync(["git", "show", `${pin}:starstream-to-wasm/tests/inputs/${entry}`],
  { cwd: repository, stdout: "pipe", stderr: "pipe" });
equal(source.exitCode, 0, source.stderr.toString());
deepStrictEqual(Buffer.from(inputs.source.$hex, "hex"), source.stdout);

async function observe() {
  if (Bun.argv[2] === "--native") {
    const executable = Bun.env.STARSTREAM_CHECKED_EFFECT_ORACLE ?? join(import.meta.dir, ".native-oracle");
    const result = Bun.spawnSync([executable], { stdin: source.stdout });
    equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString());
  }
  const [{ loadModuleGraph }, { elaborateGraph }] = await Promise.all([
    import(join(workspace, "syntax/module-graph.ts")),
    import(join(workspace, "typecheck/run.ts")),
  ]);
  const directory = await mkdtemp(join(tmpdir(), "starstream-checked-effect-input-"));
  try {
    const path = join(directory, entry);
    await Bun.write(path, source.stdout);
    return observeKrs(elaborateGraph(loadModuleGraph(path)) as Program, entry);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

const facts = await observe();
const diagnostic = JSON.stringify(facts, (_key, value) => {
  if (value === null || typeof value !== "object" || Array.isArray(value)) return value;
  return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
