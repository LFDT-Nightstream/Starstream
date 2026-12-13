import { expect, test } from "bun:test";
import { logicalReplayEncoding, observeSnapshot } from "./guest-transaction";
import { methods, projectInstanceObservations } from "./interleave";

const target = { Declared: { module: "callee.star", kind: "Script", name: "work" } };
const caller = { Coordinator: { id: 0, declaration: target } };
const callee = { Coordinator: { id: 1, declaration: target } };
const utxo = (id: number) => ({ Handle: { id } });
const token = (id: number) => ({ TokenHandle: { id } });

function project(sent: unknown[], received: unknown[]) {
  const encoding = logicalReplayEncoding();
  const projected = projectInstanceObservations([
    { Call: { caller, callee, target, arguments: sent } },
    { Enter: { process: callee, target, arguments: received } },
  ], encoding);
  if ("unavailable" in projected) throw new Error(projected.unavailable);
  const [[call], [entry]] = projected.instances;
  if (call.event !== "call_coordinator" || entry.event !== "enter_call") throw new Error("Missing call or entry");
  return { call, entry, encoding };
}

test("renaming handles preserves ordinary arguments and retains typed lanes in parameter order", () => {
  const { call, entry, encoding } = project([7, utxo(3), 42, token(8)], [7, utxo(19), 42, token(9)]);
  expect(call.arguments).toEqual(encoding.arguments(target, [7, 42]));
  expect(entry.arguments).toEqual(call.arguments);
  expect(call.resources).toEqual({ kinds: 9, handles: [3, 8, 0, 0] });
  expect(entry.resources).toEqual({ kinds: 9, handles: [19, 9, 0, 0] });
});

test("ordinary values remain observable and resource-only calls have the unit root", () => {
  const { call, entry } = project([7, utxo(3)], [8, utxo(3)]);
  expect(call.arguments).not.toEqual(entry.arguments);
  expect(project([utxo(1)], [utxo(2)]).entry.arguments).toEqual([0, 0, 0, 0]);
});

test("resource lanes respect the native width and handle range", () => {
  expect(() => project([1, 2, 3, 4, 5].map(utxo), [])).toThrow("More than four");
  expect(() => project([token(2 ** 32)], [])).toThrow("u32");
});

test("malformed handles cannot alias lane zero", () => {
  for (const id of [null, false, "", " ", [], -1, 0.5]) {
    expect(() => project([{ Handle: { id } }], [])).toThrow("u32");
  }
  expect(() => project([{ ...utxo(0), ...token(1) }], [])).toThrow("Ambiguous");
  expect(project([token(0)], []).call.resources).toEqual({ kinds: 2, handles: [0, 0, 0, 0] });
});

test("overlapping ABI names cannot be represented by a name-only component selector", () => {
  const resource = { Declared: { module: "overlap.star", kind: "Utxo", name: "Counter" } };
  const overlap = { Method: { name: "read", rest: { Method: { name: "read", rest: "End" as const } } } };
  expect(() => methods(resource, overlap, logicalReplayEncoding())).toThrow("Ambiguous component method selector read");
  expect(() => observeSnapshot({
    resource, point: 1, storage: {}, arguments: [], locals: {}, methods: overlap,
  }, { $hex: "00" }, "Counter")).toThrow("Ambiguous component method selector read");
});
