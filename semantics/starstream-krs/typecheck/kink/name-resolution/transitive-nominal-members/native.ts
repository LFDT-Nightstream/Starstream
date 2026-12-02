import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { nativeDiagnosticCategory } from "../../native-diagnostic";
import { entry, fixtureFromEntry, fixtureInputs, runtimeId, testName } from "./fixture";

const request = await Bun.stdin.json();
assert.equal(request.protocol, "kink-implementation/6");

function runNative(executable: string, mode: string, inputs: unknown) {
  const result = Bun.spawnSync([executable, mode], { stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol, inputs,
  })) });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString());
}

switch (Bun.argv[2]) {
  case "check": {
    const [name, ...rest] = request.inputs.graph.Modules.entries as (string | { $string: string })[];
    assert.equal(rest.length, 0);
    const id = fixtureFromEntry(typeof name === "string" ? name : name.$string);
    const executable = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
    const result = runNative(executable, "--graph-check", await fixtureInputs(id));
    if (result.end === "final") {
      console.log(JSON.stringify(result));
    } else {
      const reason = nativeDiagnosticCategory(result, {
        E0017: "unknown-namespace",
        E0048: "abi-method-not-found",
      });
      console.log(JSON.stringify({
        end: "rejected", refused: { end: "crate::module_graph::reject", reason }, readings: [],
      }));
    }
    break;
  }
  case "run": {
    const module = entry(runtimeId);
    assert.equal(request.inputs.entry, module);
    const target = { module, index: 0 };
    assert.deepEqual(request.inputs.invocations, [{ RunTest: target }]);
    const executable = Bun.env.STARSTREAM_TRANSITIVE_RUNTIME_ORACLE ?? join(packageDirectory,
      "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-token-output-oracle");
    const result = runNative(executable, "--embedded-test", {
      ...await fixtureInputs(runtimeId), test_name: testName, scalar_events: true,
    });
    assert.equal(result.end, "final");
    assert.equal(result.cells.outcome, "returned");
    const application_events = result.cells.scalar_events.map(({ abi, name, values }: {
      abi: string; name: string; values: unknown[];
    }) => {
      assert.equal(abi, "observations");
      assert.equal(name, "value");
      return { Emit: {
        process: { Coordinator: { id: 0, declaration: { EmbeddedTest: target } } },
        declaration: { AbiEvent: { module, abi: "Observations", name: "Value" } },
        values,
      } };
    });
    console.log(JSON.stringify({
      end: "final",
      cells: { outcome: "completed", reason: "", guest: { trace: { application_events } } },
      readings: result.readings,
    }));
    break;
  }
  default: throw Error("Expected the native check or runtime observer");
}
