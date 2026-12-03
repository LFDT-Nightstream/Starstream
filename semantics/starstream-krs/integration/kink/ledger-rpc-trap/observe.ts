import assert from "node:assert/strict";
import { join } from "node:path";
import { observeGuest } from "./guest";

const expectedHash = "6edba21983990b6c09f2a4c756847699c17f6711009e852855fe0deb730ce55f";
type Methods = "End" | { Method: { name: string; rest: Methods } };

type Native = {
  created: { count: number; registration_order: string[]; state: { n: number; yield: number } };
  spin: { trap: string; budget: number };
  fail: { trap: string };
  get: { same_saved_suspension: boolean; type: string; value: number };
};
const request = await Bun.stdin.json() as { protocol: string; inputs: { source: { $hex: string }; entry_path: string } };
assert.equal(request.protocol, "kink-implementation/6");
assert.equal(request.inputs.entry_path, "spinner.star");
const source = Buffer.from(request.inputs.source.$hex, "hex");
const sourceHash = new Bun.CryptoHasher("sha256").update(source).digest("hex");
assert.equal(sourceHash, expectedHash);

function observation(point: number, n: unknown, methods: string[], result: { ty: string; value: unknown }) {
  return { constructor: { count: 1, point, storage: { n }, methods }, spin: { returns: false },
    fail: { kind: "explicit-error" }, get: result };
}

let projected: ReturnType<typeof observation>;
if (Bun.argv[2] === "native") {
  const path = join(import.meta.dir, "spinner.star");
  assert.deepEqual(source, Buffer.from(await Bun.file(path).arrayBuffer()));
  const oracle = Bun.env.STARSTREAM_SPINNER_ORACLE ?? join(import.meta.dir, "observe-native");
  const native = Bun.spawnSync([oracle, path]);
  assert.equal(native.exitCode, 0, native.stderr.toString());
  const { created, spin, fail, get } = JSON.parse(native.stdout.toString()) as Native;
  assert.equal(created.count, 1);
  assert.deepEqual(spin, { trap: "out-of-fuel", budget: 1_000_000 });
  assert.equal(fail.trap, "unreachable");
  assert.equal(get.same_saved_suspension, true);
  projected = observation(created.state.yield, created.state.n, created.registration_order, { ty: get.type, value: get.value });
} else {
  assert.equal(Bun.argv[2], "checked");
  const { constructor, fail, get } = await observeGuest(source);
  assert.equal(fail.class, "finished", fail.reason);
  assert.equal(fail.cells.outcome, "trap");
  assert.deepEqual(fail.cells.guest_outcome, { Trapped: { kind: "explicit-error" } });
  assert.equal(get.class, "finished", get.reason);
  assert.equal(get.cells.outcome, "completed");
  const result = (get.cells.guest_outcome as { Returned: { ty: string; value: unknown } }).Returned;
  assert.ok(result);
  const methods = [];
  for (let node = constructor.methods as Methods; node !== "End"; node = node.Method.rest) methods.push(node.Method.name);
  projected = observation(constructor.point, constructor.storage.n, methods, { ty: result.ty, value: result.value });
}
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify({ source_sha256: sourceHash, ...projected }) }, readings: [] }));
