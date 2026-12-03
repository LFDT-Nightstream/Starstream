// Run from any directory with KRS pointing to the configured krs executable.
import { join } from "node:path";
import { packageDirectory, runDefinition as run } from "../krs-run";
import { loadModuleGraph } from "../syntax/module-graph";
import { checkedProgram, elaborateGraph } from "./run";
import { interpretProgram } from "../interpret/run";
import { cardanoFixture, executionFixtures, moduleFixture, resourceFixtures } from "../interpret/kink/fixtures";

const fixtures = [
  ["interpret/kink/fixtures/resources/source-utxo-continuation.star", "finished", undefined],
  ["typecheck/kink/fixtures/utxo-private-storage.star", "refused", "explicit-disclosure-required"],
  ["../../starstream-to-wasm/tests/inputs/if_expression.star", "finished", undefined],
  ["interpret/kink/fixtures/arithmetic/integer-matrix-u64.star", "finished", undefined],
  ["typecheck/kink/fixtures/duplicate-local.star", "refused", "duplicate-local"],
] as const;

for (const [fixture, expectedClass, expectedReason] of fixtures) {
  const parsed = run("starstream-syntax", "parse", fixture);
  if (parsed.class !== "finished" || parsed.cells.ast === undefined) {
    throw new Error(`No AST exported for ${fixture}`);
  }
  const ast = JSON.stringify(parsed.cells.ast);
  const fromAst = run("starstream-krs", "check", "--input", `PGM=${ast}`);
  const fromSource = run("starstream-krs", "check", fixture);
  if (fromAst.class !== expectedClass || fromAst.reason !== expectedReason) {
    throw new Error(`Unexpected checker verdict for ${fixture}: ${JSON.stringify(fromAst)}`);
  }
  if (JSON.stringify(fromAst) !== JSON.stringify(fromSource)) {
    throw new Error(`Direct and transferred checker ends differ for ${fixture}`);
  }
  console.log(`${fixture}: the transferred AST and direct source agree (${expectedReason ?? expectedClass})`);
}

for (const { fixture, actions, outcome, observations } of [...executionFixtures, ...resourceFixtures]) {
  const parsed = run("starstream-syntax", "parse", fixture);
  const typed = run("starstream-typecheck", "main", "--input", `PGM=${JSON.stringify(parsed.cells.ast)}`);
  if (typed.class !== "finished" || typed.cells.typed_program === undefined) {
    throw new Error(`No typed program exported for ${fixture}`);
  }

  const actionInput = ["--input", `ACTIONS=${JSON.stringify(actions)}`];
  const program = typed.cells.typed_program;
  const isScript = actions.every((action) => "CallScript" in action);
  const fromTyped = isScript
    ? interpretProgram(program, actions)
    : run("starstream-krs", "typed-runtime", "--input", `PGM=${JSON.stringify(program)}`, ...actionInput);
  const fromSource = run("starstream-krs", "main", fixture, ...actionInput);
  for (const end of [fromTyped, fromSource]) {
    if (end.class !== "finished" || end.cells.outcome !== outcome ||
        JSON.stringify(end.cells.observations) !== JSON.stringify(observations)) {
      throw new Error(`Unexpected execution end for ${fixture}: ${JSON.stringify(end)}`);
    }
  }
  console.log(`${fixture}: the parsed AST and typed program carry through to execution (${outcome})`);
}

const graph = elaborateGraph(loadModuleGraph(join(packageDirectory, moduleFixture.fixture)));
const graphExecution = interpretProgram(graph, moduleFixture.actions, "entry.star");
if (graphExecution.class !== "finished" || graphExecution.cells.outcome !== moduleFixture.outcome ||
    JSON.stringify(graphExecution.cells.observations) !== JSON.stringify(moduleFixture.observations)) {
  throw new Error(`Unexpected module graph execution: ${JSON.stringify(graphExecution)}`);
}
const dependencyExecution = interpretProgram(graph, moduleFixture.actions, "dependency.star");
if (dependencyExecution.class !== "refused" || dependencyExecution.reason !== "unknown-module-entry") {
  throw new Error(`Dependency accepted as an entry: ${JSON.stringify(dependencyExecution)}`);
}

const hostProgram = checkedProgram(join(packageDirectory, cardanoFixture.fixture), cardanoFixture.witBindings);
const hostResult = interpretProgram(hostProgram, cardanoFixture.actions, undefined, cardanoFixture.replies);
if (hostResult.class !== "finished" || hostResult.cells.outcome !== "completed" ||
    JSON.stringify(hostResult.cells.observations) !== JSON.stringify(["script:context:i64:8192"])) {
  throw new Error(`Unexpected result from source-backed host calls: ${JSON.stringify(hostResult)}`);
}
