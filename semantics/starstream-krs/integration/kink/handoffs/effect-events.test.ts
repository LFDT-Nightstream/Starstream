import { expect, test } from "bun:test";
import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { interpretProgram } from "../../../interpret/run";
import { componentEventName, type EventDeclaration } from "../../../typed-ast/event";

type Emission = { Emit: { declaration: EventDeclaration; values: number[] } };

// Both backends consume the same source bytes. The embedded test returns unit
// regardless of event order, so compare the complete ordered u32 event stream.
for (const [entry, expected] of [
  ["effect_raise.star", [1, 2, 3, 4, 5]],
  ["effect_raise_params.star", [1, 65]],
] as const) {
  test(entry, async () => {
    const path = join(packageDirectory, "../../starstream-to-wasm/tests/inputs", entry);
    const source = { $hex: Buffer.from(await Bun.file(path).bytes()).toString("hex") };
    const graph = await loadFixtureGraph({
      source, entry_path: entry, workspace: false, fixture_paths: [], fixture_sources: [],
    });
    const run = interpretProgram(elaborateGraph(graph), [{ RunTest: { module: entry, index: 0 } }], entry);
    expect(run.class).toBe("finished");
    expect(run.cells.outcome).toBe("completed");
    const guest = run.cells.guest as { trace: { application_events: Emission[] } };
    const events = guest.trace.application_events.map(({ Emit: { declaration, values } }) => ({
      ...componentEventName(declaration), params: values.map(value => `u32:${value}`),
    }));
    expect(events).toEqual(expected.map(value => ({ abi: "foo", name: "log", params: [`u32:${value}`] })));

    const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
    const native = Bun.spawnSync([oracle], { stdin: Buffer.from(JSON.stringify({
      protocol: "kink-implementation/6",
      inputs: { source, actions: [{ RunTest: { index: 0 } }], report_scalar_events: true },
    })) });
    expect(native.exitCode, native.stderr.toString()).toBe(0);
    const answer = JSON.parse(native.stdout.toString());
    expect(answer.cells.outcome).toBe("completed");
    expect(answer.cells.events).toEqual(events);
  }, 120_000);
}
