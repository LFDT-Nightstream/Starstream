import { equal, deepEqual, match, notEqual } from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { interpretProgram } from "../../../run";

const fixtures = [
  { entry: "right-operand.star", test: "probe", payloads: [1, 2, 8, 9] },
  { entry: "suspended-argument.star", test: "complete value after resume", payloads: [4, 1, 2, 7, 11] },
] as const;
const native = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");

for (const fixture of fixtures) {
  const sourcePath = join(import.meta.dir,"disagreements",fixture.entry);
  const source = { $hex: Buffer.from(await Bun.file(sourcePath).arrayBuffer()).toString("hex") };
  const protocol = "kink-implementation/6";
  const inputs = { source, entry_path: fixture.entry };
  const checked = Bun.spawnSync([native, "--graph-check"], { stdin: Buffer.from(JSON.stringify({ protocol, inputs })) });
  equal(checked.exitCode, 0, checked.stderr.toString());
  equal((parseExactJson(checked.stdout.toString()) as { end: string }).end, "final");

  const reference = Bun.spawnSync([native, "--embedded-test"], { stdin: Buffer.from(JSON.stringify({
    protocol, inputs: { ...inputs, test_name: fixture.test, scalar_events: true },
  }))});
  const diagnostic = reference.stderr.toString();
  notEqual(reference.exitCode, 0);
  match(diagnostic, /failed to validate component output/);
  match(diagnostic, /type mismatch: expected i64 but nothing on stack/);

  const artifact = elaborateGraph(loadModuleGraph(sourcePath));
  const guest = interpretProgram(artifact,[{ RunTest: { module: fixture.entry, index: 0 } }],fixture.entry);
  equal(guest.class, "finished");
  equal(guest.cells.outcome, "completed");
  const { trace } = guest.cells.guest as { trace: { application_events: { Emit: { values: unknown[] } }[] } };
  deepEqual(trace.application_events.map(({ Emit }) => Emit.values), fixture.payloads.map((value) => [value]));
  console.log(JSON.stringify({ entry: fixture.entry, native_typecheck: "accepted", native_error: diagnostic.trim(),
    guest: guest.cells.outcome, payloads: fixture.payloads }));
}
