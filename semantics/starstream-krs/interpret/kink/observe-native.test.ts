import { expect, test } from "bun:test";
import { handleRequest } from "./observe-native";

import program from "./cases/artifacts/empty-handler-pgm.json";

function trap(kind?: string, wrappingSucceeds = false) {
  const module = "effect-handler-boundaries.star";
  const request = {
    protocol: "kink-implementation/6",
    inputs: { program, entry: module, invocations: [{ RunTest: { module, index: 3 } }] },
  };
  return handleRequest(JSON.stringify(request), async payload => {
    const { inputs } = payload as { inputs: { check_overflows: boolean } };
    const outcome = !inputs.check_overflows && wrappingSucceeds ? "completed" : "trap";
    return { end: "final", cells: { outcome, observations: [], trap_kind: kind } };
  }).then(raw => JSON.parse(raw).cells.guest_outcome.Trapped.kind);
}

test("native trap comparisons require a cause and preserve non-arithmetic failures", async () => {
  await expect(trap()).rejects.toThrow("no observed cause");
  expect(await trap("unhandled-effect")).toBe("unhandled-effect");
  expect(await trap("unavailable-resource-method")).toBe("unavailable-resource-method");
  expect(await trap("wasm-unreachable")).toBe("wasm-unreachable");
  expect(await trap("wasm-unreachable", true)).toBe("integer-trap");
  expect(await trap("unhandled-effect", true)).toBe("unhandled-effect");
});

test("one persistent observer handles an overflow, a malformed row and two clean requests", () => {
  const module = "effect-handler-boundaries.star";
  const request = (index: number) => JSON.stringify({
    protocol: "kink-implementation/6",
    inputs: { program, entry: module, invocations: [{ RunTest: { module, index } }] },
  });
  const result = Bun.spawnSync(["bun", import.meta.dir + "/observe-native.ts", "--serve", "test"], {
    stdin: Buffer.from([request(3), "{", request(0), request(1), ""].join("\n")),
    timeout: 30_000,
  });
  expect(result.exitCode, result.stderr.toString()).toBe(0);
  const [hello, overflow, invalid, first, second] = result.stdout.toString().trim().split("\n").map(line => JSON.parse(line));
  expect(hello).toEqual({ serve: "kink-adapter-serve/1", leg: "test" });
  expect(JSON.parse(overflow.row.stdout).cells.guest_outcome.Trapped.kind).toBe("integer-trap");
  expect(invalid.row.status).toBe(1);
  for (const { row } of [first, second]) {
    expect(row.status).toBe(0);
    expect(JSON.parse(row.stdout).cells.outcome).toBe("completed");
  }
}, 35_000);

test("module, entry and checked body substitutions fail before native execution", async () => {
  const entry = "effect-handler-boundaries.star";
  const inputs = { program, entry, invocations: [{ RunTest: { module: entry, index: 0 } }] };
  const run = (changes: object) => handleRequest(
    JSON.stringify({ protocol: "kink-implementation/6", inputs: { ...inputs, ...changes } }),
    async () => { throw new Error("unexpected native call"); },
  );
  await expect(run({ invocations: [{ RunTest: { module: "other.star", index: 0 } }] })).rejects.toThrow("RunTest module");
  await expect(run({ entry: "other.star", invocations: [{ RunTest: { module: "other.star", index: 0 } }] })).rejects.toThrow("entry differs");
  const changed = structuredClone(program);
  changed.Modules.modules[0].Module.program.Definitions.definitions.pop();
  await expect(run({ program: changed })).rejects.toThrow("No native source binding");
});

test("empty returned resource history requires a measured zero allocation count", async () => {
  const entry = "effect-handler-boundaries.star";
  const inputs = { program, entry, invocations: [{ RunTest: { module: entry, index: 0 } }] };
  const request = JSON.stringify({ protocol: "kink-implementation/6", inputs });
  const observed = (primary_utxos?: number) => handleRequest(request, async () => ({
    end: "final", cells: { outcome: "completed", observations: [], primary_utxos },
  })).then(raw => JSON.parse(raw).cells.guest_outcome);
  await expect(observed()).rejects.toThrow("Missing native UTXO allocation count");
  expect(await observed(0)).toEqual({ Returned: { ty: "Unit", value: "Unit", resources: {} } });
  expect(await observed(1)).toBe("Pending");
});
