// Differential checks over canonical typed emission cases. Keep i64 values exact
// both in the authored vectors and across CLI boundaries.
import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory, parseExactJson, runDefinition } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { lowerCoreModule } from "../../core";
import { renderCoreWat, type CoreWasmModule } from "../../core-wat";

const max = (1n << 63n) - 1n;
const min = -(1n << 63n);
type Vector = [args: bigint[], expected: bigint | "unit" | "integer-trap"];
const suites: Record<string, [name: string, vectors: Vector[]]> = {
  "add-checked": ["add", [
    [[-23n, 65n], 42n], [[max, 1n], "integer-trap"], [[min, -1n], "integer-trap"],
  ]],
  "add-wrapping": ["add", [
    [[-23n, 65n], 42n], [[max, 1n], min], [[min, -1n], max],
  ]],
  "integer-radix": ["main", [[[], 288n]]],
  "parameter-offset": ["shifted", [[[39n], 42n]]],
  "bitwise-precedence": ["prec", [[[4n, 72n, 127n], 12n]]],
  "bitwise-shl": ["shl", [
    [[3n, 4n], 48n], [[1n, 63n], min], [[1n, 64n], "integer-trap"], [[1n, -1n], "integer-trap"],
  ]],
  "bitwise-shr": ["shr", [
    [[16n, 2n], 4n], [[-8n, 1n], -4n], [[min, 63n], -1n],
    [[1n, 64n], "integer-trap"], [[-8n, -1n], "integer-trap"],
  ]],
  "conditional-value": ["main", [[[], 2n]]],
  "conditional-unit": ["main", [[[], "unit"]]],
};

function exactInteger(value: unknown): bigint {
  if (typeof value === "number" && Number.isSafeInteger(value)) return BigInt(value);
  if (typeof value === "string" && /^-?\d+$/.test(value)) return BigInt(value);
  if (JSON.isRawJSON(value)) return BigInt(JSON.stringify(value));
  if (typeof value === "object" && value !== null && "$int" in value && typeof value.$int === "string") {
    return BigInt(value.$int);
  }
  throw new Error("Expected an exact fixture integer");
}

type GuestResult = {
  outcome: "completed" | "trap";
  guest_outcome: { Returned: { ty: string; value: unknown } } | { Trapped: { kind: string } };
};

function scalarGuestResult({ outcome, guest_outcome }: GuestResult): string {
  if (outcome === "trap" && "Trapped" in guest_outcome) {
    assert.equal(guest_outcome.Trapped.kind, "integer-trap");
    return "integer-trap";
  }
  assert.equal(outcome, "completed");
  assert.ok("Returned" in guest_outcome);
  if (guest_outcome.Returned.ty === "Unit") {
    assert.equal(guest_outcome.Returned.value, "Unit");
    return "unit";
  }
  assert.equal(guest_outcome.Returned.ty, "I64");
  return `i64:${exactInteger(guest_outcome.Returned.value)}`;
}

function native(source: string, checked: boolean, name: string, args: bigint[]): string {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const response = Bun.spawnSync([oracle], {
    stdin: Buffer.from(JSON.stringify({
      protocol: "kink-implementation/6",
      inputs: {
        source: { $hex: source },
        check_overflows: checked,
        report_trap_kind: true,
        actions: [{ CallScript: { name, arguments: args.map(value => JSON.rawJSON(String(value))) } }],
      },
    })),
  });
  assert.equal(response.exitCode, 0, response.stderr.toString());
  const reply = parseExactJson(response.stdout.toString()) as {
    end: string; reason?: string; cells: { outcome: string; observations: string[]; trap_kind?: string };
  };
  assert.equal(reply.end, "final", reply.reason);
  const { outcome, observations, trap_kind } = reply.cells;
  if (outcome === "trap") {
    // These scalar fixtures isolate checked arithmetic as the only source of unreachable.
    assert.equal(trap_kind, "wasm-unreachable");
    assert.deepEqual(observations, []);
    return "integer-trap";
  }
  assert.equal(outcome, "completed");
  assert.equal(observations.length, 1);
  const prefix = `script:${name}:`;
  assert.ok(observations[0].startsWith(prefix));
  return observations[0].slice(prefix.length);
}

function executeBinary(artifact: CoreWasmModule, name: string, args: bigint[]): string {
  const wat = Buffer.from(renderCoreWat(artifact));
  const wasmTools = Bun.env.WASM_TOOLS ?? Bun.which("wasm-tools");
  const cmd = wasmTools ? [wasmTools, "parse", "-"] : [Bun.env.WAT2WASM ?? "wat2wasm", "-", "-o", "-"];
  const binary = Bun.spawnSync(cmd, { stdin: wat });
  assert.equal(binary.exitCode, 0, binary.stderr.toString());
  const executable = new WebAssembly.Module(binary.stdout);
  const instance = new WebAssembly.Instance(executable);
  const target = instance.exports[name];
  assert.equal(typeof target, "function");
  try {
    const result: unknown = (target as (...values: bigint[]) => unknown)(...args);
    if (result === undefined) return "unit";
    assert.equal(typeof result, "bigint");
    return `i64:${result}`;
  } catch (error) {
    if (error instanceof WebAssembly.RuntimeError && /unreachable/i.test(error.message)) return "integer-trap";
    throw error;
  }
}

type I64Argument = {
  "ScriptValSyntax::I64Const": { value: { $token: { sort: "SignedIntLit" | "NatLit"; text: string } } };
};
type ScriptArguments = I64Argument | { "ScriptValsSeq::Cons": { head: I64Argument; tail: ScriptArguments } };

function scriptArgument(value: bigint): I64Argument {
  return { "ScriptValSyntax::I64Const": {
    value: { $token: { sort: value < 0n ? "SignedIntLit" : "NatLit", text: value.toString() } },
  } };
}

function scriptArguments(head: bigint, tail: bigint[]): ScriptArguments {
  const argument = scriptArgument(head);
  if (tail.length === 0) return argument;
  const [next, ...rest] = tail;
  return { "ScriptValsSeq::Cons": { head: argument, tail: scriptArguments(next, rest) } };
}

function executeSemantics(artifact: CoreWasmModule, name: string, args: bigint[]): string {
  const exportName = JSON.stringify(name);
  const [first, ...rest] = args;
  const invocation = args.length === 0
    ? { Invoke: { name: exportName } }
    : { InvokeArgs: { name: exportName, args: scriptArguments(first, rest) } };
  const program = { "WasmDocumentSeq::Cons": {
    // ScriptCmd also has ComponentSyntax::Text. Keep the Core module's identity
    // when widening the artifact's Module sort into the script command sort.
    head: { "MvpModule::Text": artifact.Text },
    tail: invocation,
  } };

  // Pass the typed script directly, keeping the WAT renderer out of this path.
  const end = runDefinition("wasm-krs", "main", "--input", `PGM=${JSON.stringify(program)}`);
  const { results, status } = end.cells;
  if (end.class === "refused") {
    assert.equal(end.reason, "unreachable");
    assert.deepEqual(status, { Trapped: { msg: "unreachable" } });
    assert.equal(results, "Nil");
    return "integer-trap";
  }
  assert.equal(end.class, "finished");
  assert.equal(status, "Done");
  if (results === "Nil") return "unit";
  const resultList = results as { Cons: { head: { CoreRes: { val: { ValI64: { v: unknown } } } }; tail: unknown } };
  const { head, tail } = resultList.Cons;
  assert.equal(tail, "Nil");
  const bits = exactInteger(head.CoreRes.val.ValI64.v);
  assert.equal(bits, BigInt.asUintN(64, bits), "wasm-krs must return a 64-bit word");
  return `i64:${BigInt.asIntN(64, bits)}`;
}

type Fixture = {
  inputs: { ENTRY: string; PGM: { "$data-file": string }; CHECK_OVERFLOWS: boolean };
  provenance: { found_by: string };
};

function interpreter(graph: unknown, entry: string, checked: boolean, name: string, args: bigint[]): string {
  const actions = [{ CallExport: { name, arguments: args.map(value => ({ $int: String(value) })) } }];
  const result = runDefinition("starstream-interpret", "run",
    "--input", `PGM=${JSON.stringify(graph)}`,
    "--input", `ENTRY=${JSON.stringify(entry)}`,
    "--input", `CHECK_OVERFLOWS=${checked}`,
    "--input", `ACTIONS=${JSON.stringify(actions)}`);
  assert.equal(result.class, "finished", result.reason);
  return scalarGuestResult(result.cells as GuestResult);
}

function compare(peer: string, actual: string, expected: string) {
  assert.equal(actual, expected, `${peer} returned ${actual}, expected ${expected}`);
}

const cases = join(import.meta.dir, "cases");
const ids = Bun.argv.slice(2);
if (!ids.length) {
  ids.push(...Object.keys(suites));
  const files = Array.from(new Bun.Glob("*.toml").scanSync(cases));
  assert.deepEqual(ids.map(id => id + ".toml").sort(), files.sort(), "Cover every successful Core case");
}
for (const id of ids) {
  assert.ok(Object.hasOwn(suites, id), `Unknown Core case ${id}`);
  const [name, vectors] = suites[id];
  assert.ok(vectors.length, `Missing invocation vectors for ${id}`);
  const fixture = Bun.TOML.parse(await Bun.file(join(cases, id + ".toml")).text()) as Fixture;
  const { PGM, ENTRY, CHECK_OVERFLOWS } = fixture.inputs;
  assert.equal(typeof CHECK_OVERFLOWS, "boolean");
  const path = join(packageDirectory, "../..", fixture.provenance.found_by);
  const source = Buffer.from(await Bun.file(path).bytes()).toString("hex");
  const modules = loadModuleGraph(path);
  assert.deepEqual(modules.Modules.entries, [ENTRY], id + ": unexpected entry module");
  const graph = elaborateGraph(modules);
  const saved = parseExactJson(await Bun.file(join(cases, PGM["$data-file"])).text());
  assert.deepEqual(graph, saved, id + ": KINK fixture differs from the current checker output");
  const artifact = lowerCoreModule(graph, ENTRY, CHECK_OVERFLOWS);
  for (const [args, value] of vectors) {
    const expected = typeof value === "bigint" ? `i64:${value}` : value;
    const label = `${id} ${name}(${args.join(", ")})`;
    compare(label + " native", native(source, CHECK_OVERFLOWS, name, args), expected);
    compare(label + " binary", executeBinary(artifact, name, args), expected);
    compare(label + " wasm-krs", executeSemantics(artifact, name, args), expected);
    compare(label + " interpreter", interpreter(graph, ENTRY, CHECK_OVERFLOWS, name, args), expected);
    console.log(`${label} => ${expected}`);
  }
  if (id === "add-wrapping") {
    // Negative control: a valid module with the wrong opcode still terminates.
    const mutated = parseExactJson(JSON.stringify(artifact, (_, term) =>
      term === "I64Add" ? "I64And" : term)) as CoreWasmModule;
    const wrong = executeBinary(mutated, name, [-23n, 65n]);
    assert.equal(wrong, "i64:65");
    assert.throws(() => compare("mutant", wrong, "i64:42"), /mutant returned i64:65/);
  }
}
