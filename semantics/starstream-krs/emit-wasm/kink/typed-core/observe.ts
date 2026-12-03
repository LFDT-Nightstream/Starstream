import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { packageDirectory, parseExactJson, runDefinition } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { invokeExport } from "../../../interpret/run";
import { lowerCoreModule } from "../../core";
import { renderCoreWat, type CoreWasmModule } from "../../core-wat";

type Inputs = {
  entry_path: string;
  source: { $hex: string };
  test_name: string;
  fixture_arguments: unknown[];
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

function native(protocol: string, inputs: Inputs, args: bigint[]): string {
  const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
    join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
  const completed = Bun.spawnSync([oracle, "--checked-integer"], {
    stdin: Buffer.from(JSON.stringify({
      protocol,
      inputs: {
        source: inputs.source,
        width: "i64",
        target: { name: inputs.test_name, arguments: args.map(String) },
      },
    })),
  });
  assert.equal(completed.exitCode, 0, completed.stderr.toString());
  const answer = parseExactJson(completed.stdout.toString()) as { end: string; cells: GuestResult };
  assert.equal(answer.end, "final");
  return scalarGuestResult(answer.cells);
}

function nativeComponent(protocol: string, inputs: Inputs, args: bigint[]): string {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const response = Bun.spawnSync([oracle], {
    stdin: Buffer.from(JSON.stringify({
      protocol,
      inputs: {
        pgm: { $text: Buffer.from(inputs.source.$hex, "hex").toString("utf8") },
        actions: [{ CallScript: { name: inputs.test_name, arguments: args.map(value => JSON.rawJSON(value.toString())) } }],
      },
    })),
  });
  assert.equal(response.exitCode, 0, response.stderr.toString());
  const reply = parseExactJson(response.stdout.toString()) as {
    end: string; cells: { outcome: string; observations: string[] };
  };
  assert.equal(reply.end, "final");
  assert.equal(reply.cells.outcome, "completed");
  assert.equal(reply.cells.observations.length, 1);
  const [observation] = reply.cells.observations;
  const prefix = `script:${inputs.test_name}:`;
  assert.ok(observation.startsWith(prefix));
  const value = observation.slice(prefix.length);
  assert.match(value, /^(?:unit|i64:-?\d+)$/);
  return value;
}

async function checkFixture(inputs: Inputs) {
  const graph = await loadFixtureGraph({
    entry_path: inputs.entry_path,
    source: inputs.source,
    fixture_paths: [],
    fixture_sources: [],
    workspace: false,
  });
  return elaborateGraph(graph);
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

async function executeSemantics(artifact: CoreWasmModule, name: string, args: bigint[]): Promise<string> {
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

  const directory = await mkdtemp(join(tmpdir(), "starstream-wasm-semantic-peer-"));
  try {
    const path = join(directory, "invoke.json");
    await Bun.write(path, JSON.stringify({ inputs: { PGM: program } }));
    const result = runDefinition("wasm-krs", "main", "--case", path);
    const { results, status } = result.cells;
    if (result.class === "refused") {
      assert.equal(result.reason, "unreachable");
      assert.deepEqual(status, { Trapped: { msg: "unreachable" } });
      assert.equal(results, "Nil");
      return "integer-trap";
    }
    assert.equal(result.class, "finished");
    assert.equal(status, "Done");
    if (results === "Nil") return "unit";
    const resultList = results as { Cons: { head: { CoreRes: { val: { ValI64: { v: unknown } } } }; tail: unknown } };
    const { head, tail } = resultList.Cons;
    assert.equal(tail, "Nil");
    return `i64:${BigInt.asIntN(64, exactInteger(head.CoreRes.val.ValI64.v))}`;
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

function executeInterpreter(checked: unknown, inputs: Inputs, args: bigint[]): string {
  const result = invokeExport(checked, {
    contract: inputs.entry_path,
    name: inputs.test_name,
    arguments: args.map(value => ({ $int: value.toString() })),
  });
  assert.equal(result.class, "finished", result.reason);
  return scalarGuestResult(result.cells as GuestResult);
}

async function executeChecked(inputs: Inputs, args: bigint[]): Promise<string> {
  const checked = await checkFixture(inputs);
  if (Bun.argv.includes("--interpret")) return executeInterpreter(checked, inputs, args);

  const artifact = lowerCoreModule(checked, inputs.entry_path);
  return Bun.argv.includes("--wasm-krs")
    ? executeSemantics(artifact, inputs.test_name, args)
    : executeBinary(artifact, inputs.test_name, args);
}

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
const args = inputs.fixture_arguments.map(exactInteger);
const observation = Bun.argv.includes("--native-component")
  ? nativeComponent(protocol, inputs, args)
  : Bun.argv.includes("--native") ? native(protocol, inputs, args) : await executeChecked(inputs, args);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: observation }, readings: [] }));
