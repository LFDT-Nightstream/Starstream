// Reuse scalar source cases, arguments and overflow modes from the execution flow.
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { parse } from "smol-toml";
import { packageDirectory } from "../../krs-run";
import { checkedProgram } from "../../typecheck/run";
import { buildComponent } from "../build";

type Argument = boolean | number | bigint | { $int: string };
type Program = {
  id: string;
  file: string;
  inputs: { check_overflows?: boolean; actions: { CallScript: { name: string; arguments: Argument[] } }[] };
};
const repository = resolve(packageDirectory, "../..");
const nativeOracle = join(packageDirectory, "target/debug/starstream-native-oracle");
const wasmtime = Bun.env.WASMTIME ?? "wasmtime";

function run(command: string[], input?: string) {
  return Bun.spawnSync(command, { stdin: input === undefined ? "ignore" : Buffer.from(input), stdout: "pipe", stderr: "pipe" });
}

function requireSuccess(command: string[], input?: string) {
  const result = run(command, input);
  if (result.exitCode !== 0) throw new Error(`${command[0]} failed: ${result.stderr.toString()}`);
  return result.stdout.toString().trim();
}

// Keep wide TOML integers exact through both the native JSON and Wasmtime calls.
const manifest = await Bun.file(join(packageDirectory, "integration/kink/FLOW.toml")).text();
const { program: flow } = parse(manifest, { integersAsBigInt: "asNeeded" }) as { program: Program[] };
const nativeDefectWitnesses = new Map([["native-defect-return-unreachable-tail", "42"]]);
const only = Bun.argv.slice(2);
const corpus = flow.filter(({ file, id }) => file && (only.length === 0 || only.some((path) => file.endsWith(path))) && (
  nativeDefectWitnesses.has(id) ||
  /\/integer-(matrix-[iu]|min-i)(8|16|32|64)\.star$/.test(file) ||
  /\/(scalar-locals|integer-discarded|radix-signed-binding)\.star$/.test(file) ||
  /\/mixed-u(8|32)-and-bool-arithmetic\.star$/.test(file) ||
  /\/overflow-i64-max-plus-one\.star$/.test(file) ||
  /^starstream-to-wasm\/tests\/inputs\/(add|if_expression|if_elseif_else)\.star$/.test(file)
));
if (corpus.length === 0) throw new Error("The execution flow contains no Wasm cases");

function exactArgument(value: Argument): string {
  if (typeof value === "object") return value.$int;
  if (typeof value === "number" && !Number.isSafeInteger(value)) {
    throw new Error("Expected an exact integer argument in the execution flow");
  }
  return String(value);
}

function nativeResult(source: string, { inputs }: Program) {
  return JSON.parse(requireSuccess([nativeOracle], JSON.stringify({
    protocol: "kink-implementation/6",
    inputs: { pgm: { $text: source }, ...inputs },
  }, (_key, value) => {
    if (typeof value === "bigint") return JSON.rawJSON(value.toString());
    if (value && typeof value === "object" && "$int" in value) return JSON.rawJSON(value.$int);
    return value;
  })));
}

const temp = await mkdtemp(join(tmpdir(), "starstream-emit-"));
try {
  const groups = Map.groupBy(corpus, (program) => program.file);
  let passed = 0;
  let defects = 0;
  for (const [file, programs] of groups) {
    const path = join(repository, file);
    const source = await Bun.file(path).text();
    const typed = checkedProgram(path);
    for (const [checked, cases] of Map.groupBy(programs, ({ inputs }) => inputs.check_overflows ?? true)) {
      const componentFile = join(temp, "component.wasm");
      await buildComponent(typed, checked, componentFile);
      let compared = 0;
      for (const program of cases) {
        const [{ CallScript: { name, arguments: args } }] = program.inputs.actions;
        if (program.inputs.actions.length !== 1) throw new Error(`Expected one call in ${program.id}`);
        const values = args.map(exactArgument);
        const reference = nativeResult(source, program);
        const result = run([wasmtime, "run", "--invoke", `${name.replaceAll("_", "-")}(${values.join(", ")})`, componentFile]);
        const expected = nativeDefectWitnesses.get(program.id);
        if (expected !== undefined) {
          const snapshot = await Bun.file(join(packageDirectory, "integration/kink/snapshots/native-defect", `${program.id}.json`)).json();
          if (reference.end !== snapshot.answer || reference.message !== snapshot.message) {
            throw new Error(`Changed native defect for ${program.id}: ${JSON.stringify(reference)}`);
          }
          if (result.exitCode !== 0 || result.stdout.toString().trim() !== expected) {
            throw new Error(`Failed specification witness for ${program.id}: ${result.stdout.toString()}${result.stderr.toString()}`);
          }
          defects++;
          console.log(`${program.id}: emitted component returned ${expected} and the native defect reproduced`);
          continue;
        }
        if (reference.end !== "final") throw new Error(`Native compile/run failed for ${program.id}: ${JSON.stringify(reference)}`);
        if (reference.cells.outcome === "trap") {
          if (result.exitCode === 0 || !result.stderr.toString().includes("wasm trap:")) {
            throw new Error(`Expected a Wasm trap for ${program.id}: ${result.stderr.toString()}`);
          }
        } else {
          const [observation] = reference.cells.observations;
          const value = observation.endsWith(":unit") ? "()" : observation.slice(observation.lastIndexOf(":") + 1);
          if (reference.cells.outcome !== "completed" || result.exitCode !== 0 || result.stdout.toString().trim() !== value) {
            throw new Error(`Different result for ${program.id}: expected ${value}, got ${result.stdout.toString()}${result.stderr.toString()}`);
          }
        }
        compared++;
      }
      passed += compared;
      if (compared > 0) console.log(`${file}, ${checked ? "checked" : "wrapping"}: ${compared} native comparisons agree`);
    }
  }
  console.log(`${passed} emitted component calls agree with native Starstream`);
  if (defects > 0) console.log(`${defects} native defect witnesses pass in emitted components`);
} finally {
  await rm(temp, { recursive: true, force: true });
}
