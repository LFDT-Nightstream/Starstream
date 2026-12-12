import { expect, test } from "bun:test";
import { handleRequest } from "./observe-native";

function trap(kind?: string, wrappingSucceeds = false) {
  const module = "effect-handler-boundaries.star";
  const request = {
    protocol: "kink-implementation/6",
    inputs: { entry: module, invocations: [{ RunTest: { module, index: 3 } }] },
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
