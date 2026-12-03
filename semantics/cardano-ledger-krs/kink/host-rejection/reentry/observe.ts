import assert from "node:assert/strict";
import { join } from "node:path";
import { guestOutcome, guestTrace } from "../../../../starstream-krs/integration/kink/handoffs/guest-transaction";
import { interpretProgram, invokeExport } from "../../../../starstream-krs/interpret/run";
import { loadModuleGraph } from "../../../../starstream-krs/syntax/module-graph";
import { elaborateGraph } from "../../../../starstream-krs/typecheck/run";
import { canonicalJSON } from "../../../../starstream-krs/typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { auditBindings } from "../../interface";
import { source } from "../fixture";

const entry = "context.star";
const freshHeight = 29;
const failure = { Failed: { id: 1, reason: "no fixture response for current-slot" } };
const readHeight = { CallExport: { name: "height_value", arguments: [] } };
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: { entry_path: string; source: { $hex: string } };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entry);
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.deepEqual(bytes, Buffer.from(await Bun.file(source).bytes()));
assert.equal(new Bun.CryptoHasher("sha256").update(bytes).digest("hex"),
  "996d3cacd0817a766ec388784e85e252f34b6778a0fac33e0abb2dd7b032360a");

type NativeStage = {
  outcome: string;
  diagnostic?: string;
  value?: number;
  observations: { requests: string[]; effect_frames: number; instance_frames: number };
};
type Native = {
  admission: NativeStage; trapped: NativeStage; fresh: NativeStage;
  same_store_after_admission_refusal: unknown; same_store_after_guest_trap: unknown;
};
function native(mode: string) {
  const oracle = Bun.env.STARSTREAM_CARDANO_REENTRY_ORACLE ?? join(import.meta.dir, ".native-oracle");
  const child = Bun.spawnSync([oracle], { stdin: bytes });
  assert.equal(child.exitCode, 0, child.stderr.toString());
  const result = JSON.parse(child.stdout.toString()) as Native;
  if (mode === "store-reuse") {
    return {
      afterAdmission: result.same_store_after_admission_refusal,
      afterTrap: result.same_store_after_guest_trap,
    };
  }
  const stage = ({ outcome, diagnostic, observations }: NativeStage) => ({
    outcome, diagnostic, requests: observations.requests, remaining_effect_scopes: observations.effect_frames,
  });
  assert.equal(result.trapped.observations.instance_frames, 0);
  assert.equal(result.fresh.observations.instance_frames, 0);
  return {
    admission: stage(result.admission),
    trapped: stage(result.trapped),
    fresh: { ...stage(result.fresh), value: result.fresh.value },
  };
}

function checkedStage(end: ReturnType<typeof invokeExport>) {
  const trace = guestTrace(end);
  assert.deepEqual(trace.application_events, []);
  const pending = trace.instance_events.flatMap(event => {
    if (!("HostRequested" in event)) return [];
    const { id, function: { Wit }, arguments: args, result } = event.HostRequested.request.Call;
    assert.deepEqual(args, []);
    assert.equal(result, "I64");
    assert.deepEqual([Wit.namespace, Wit.package, Wit.interface], ["starstream", "std", "cardano"]);
    return [{ id, name: Wit.name, process: event.HostRequested.process }];
  });
  const replies = trace.instance_events.flatMap(event => "HostReplied" in event ? [event.HostReplied] : []);
  const entries = trace.instance_events.flatMap(event => "Enter" in event ? [event.Enter] : []);
  const guest = end.cells.guest as { effect_scopes: unknown[] };
  assert.deepEqual(guest.effect_scopes, []);
  for (const [index, request] of pending.entries()) {
    assert.equal(request.id, index);
    assert.deepEqual(request.process, entries[0]?.process);
    assert.deepEqual(replies[index]?.process, request.process);
  }
  return { trace, pending, replies, entries, scopes: guest.effect_scopes.length };
}

async function checked() {
  const artifact = elaborateGraph(loadModuleGraph(source), await auditBindings());
  const bad = { CallExport: { name: "height_value", arguments: [0] } };
  const heightReply = { Result: { id: 0, value: 17 } };
  const invalid = interpretProgram(artifact, [bad, readHeight], entry, [heightReply]);
  assert.equal(invalid.class, "refused");
  assert.deepEqual(guestOutcome(invalid), { Refused: { reason: "invalid-export-arguments" } });
  assert.deepEqual(invalid.cells.invocations, [readHeight]);
  assert.deepEqual(invalid.cells.host_replies, [heightReply]);
  const admission = checkedStage(invalid);
  assert.deepEqual(admission.trace.instance_events, []);

  const retryReply = { Result: { id: 2, value: freshHeight } };
  const trapped = interpretProgram(artifact, [
    { CallExport: { name: "context", arguments: [] } }, readHeight,
  ], entry, [heightReply, failure, retryReply]);
  assert.equal(trapped.class, "finished");
  assert.deepEqual(guestOutcome(trapped), { Trapped: { kind: "host-failure" } });
  assert.deepEqual(trapped.cells.invocations, [readHeight]);
  assert.deepEqual(trapped.cells.host_replies, [retryReply]);
  const denied = checkedStage(trapped);
  assert.equal(denied.entries.length, 1);
  assert.deepEqual(denied.replies.map(({ reply }) => reply), [heightReply, failure]);
  const last = denied.trace.instance_events.at(-1);
  assert.deepEqual(last, { Trap: { process: denied.entries[0].process, kind: "host-failure" } });

  const freshReply = { Result: { id: 0, value: freshHeight } };
  const separate = invokeExport(artifact, { contract: entry, name: "height_value", arguments: [], replies: [freshReply] });
  assert.equal(separate.class, "finished");
  const fresh = checkedStage(separate);
  assert.equal(fresh.entries.length, 1);
  assert.deepEqual(fresh.replies.map(({ reply }) => reply), [freshReply]);
  const result = guestOutcome(separate);
  assert.ok("Returned" in result);
  assert.equal(result.Returned.ty, "I64");
  return {
    admission: { outcome: "refused-arguments", requests: admission.pending, remaining_effect_scopes: admission.scopes },
    trapped: { outcome: "host-failure", diagnostic: failure.Failed.reason,
      requests: denied.pending.map(({ name }) => name), remaining_effect_scopes: denied.scopes },
    fresh: { outcome: "returned", value: result.Returned.value,
      requests: fresh.pending.map(({ name }) => name), remaining_effect_scopes: fresh.scopes },
  };
}

const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "store-reuse" || mode === "checked");
const answer = mode === "checked" ? await checked() : native(mode);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(answer) }, readings: [] }));
