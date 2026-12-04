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
const heightReply = { Result: { id: 0, value: 17 } };
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: { entry_path: string; source: { $hex: string } };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entry);
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.deepEqual(bytes, Buffer.from(await Bun.file(source).bytes()));
const sourceSha256 = new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
assert.equal(sourceSha256,
  "996d3cacd0817a766ec388784e85e252f34b6778a0fac33e0abb2dd7b032360a");

type NativeObservations = {
  requests: string[]; effect_frames: number; instance_frames: number; queued_replies: number;
};
type NativeStage = {
  outcome: string;
  diagnostic?: string;
  value?: number;
  observations: NativeObservations;
};
type Native = {
  admission: NativeStage; trapped: NativeStage; fresh: NativeStage;
  same_store_after_admission_refusal: {
    retry: { outcome: string; value?: number }; observations: NativeObservations;
  };
  same_store_after_guest_trap: unknown;
};
function recovery(admission: { outcome: string; requests: string[]; replies: number },
  { requests, replies, coordinator_entries, value }: {
    requests: string[]; replies: number; coordinator_entries: number; value: unknown;
  }) {
  return { source_sha256: sourceSha256, entry_path: entry, export: readHeight.CallExport.name,
    admission: { outcome: admission.outcome, requests: admission.requests, remaining_replies: admission.replies },
    retry: { requests, remaining_replies: replies, coordinator_entries, returned: { type: "I64", value } } };
}

function native(mode: string) {
  const oracle = Bun.env.STARSTREAM_CARDANO_REENTRY_ORACLE ?? join(import.meta.dir,
    mode === "native-retained-retry" ? ".native-completion-oracle" : ".native-oracle");
  const child = Bun.spawnSync([oracle], { stdin: bytes });
  assert.equal(child.exitCode, 0, child.stderr.toString());
  const result = JSON.parse(child.stdout.toString()) as Native;
  if (mode === "store-reuse") {
    return {
      afterAdmission: result.same_store_after_admission_refusal,
      afterTrap: result.same_store_after_guest_trap,
    };
  }
  if (mode === "native-retained-retry") {
    const { retry, observations } = result.same_store_after_admission_refusal;
    assert.equal(retry.outcome, "returned");
    assert.equal(typeof retry.value, "number");
    for (const endpoint of [result.admission.observations, observations]) {
      assert.equal(endpoint.effect_frames, 0);
      assert.equal(endpoint.instance_frames, 0);
    }
    return recovery({ outcome: result.admission.outcome, requests: result.admission.observations.requests,
      replies: result.admission.observations.queued_replies }, {
      requests: observations.requests, replies: observations.queued_replies,
      // The frozen adapter makes one direct coordinator call and checks its s64 result.
      coordinator_entries: 1, value: retry.value,
    });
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

function checkedAdmission(artifact: unknown) {
  const bad = { CallExport: { name: "height_value", arguments: [0] } };
  const invalid = interpretProgram(artifact, [bad, readHeight], entry, [heightReply]);
  assert.equal(invalid.class, "refused");
  assert.deepEqual(guestOutcome(invalid), { Refused: { reason: "invalid-export-arguments" } });
  const { invocations: retainedInvocations, host_replies: retainedReplies } = invalid.cells;
  assert.ok(Array.isArray(retainedReplies));
  assert.deepEqual(retainedInvocations, [readHeight]);
  assert.deepEqual(retainedReplies, [heightReply]);
  const admission = checkedStage(invalid);
  assert.deepEqual(admission.trace.instance_events, []);
  return { admission, retainedInvocations, retainedReplies };
}

async function checkedRetry() {
  const artifact = elaborateGraph(loadModuleGraph(source), await auditBindings());
  const { admission, retainedInvocations, retainedReplies } = checkedAdmission(artifact);
  const continued = interpretProgram(artifact, retainedInvocations, entry, retainedReplies);
  assert.equal(continued.class, "finished");
  assert.deepEqual(continued.cells.invocations, []);
  const remaining = continued.cells.host_replies;
  assert.ok(Array.isArray(remaining));
  assert.deepEqual(remaining, []);
  const retry = checkedStage(continued);
  assert.deepEqual(retry.trace.instance_events.map(event => Object.keys(event)[0]),
    ["Enter", "HostRequested", "HostReplied", "Return"]);
  assert.equal(retry.entries.length, 1);
  const [{ process, target: { Declared }, arguments: args }] = retry.entries;
  assert.equal(Declared.module, entry);
  assert.equal(Declared.name, readHeight.CallExport.name);
  assert.deepEqual(args, []);
  assert.deepEqual(retry.replies.map(({ reply }) => reply), retainedReplies);
  const returned = retry.trace.instance_events.at(-1);
  assert.ok(returned && "Return" in returned);
  const { ty, value } = returned.Return;
  assert.equal(ty, "I64");
  assert.deepEqual(returned.Return.process, process);
  const outcome = guestOutcome(continued);
  assert.ok("Returned" in outcome);
  const result = outcome.Returned as typeof outcome.Returned & { ty: unknown; value: unknown };
  assert.deepEqual([result.ty, result.value], [ty, value]);
  return recovery({ outcome: "refused-arguments", requests: admission.pending.map(({ name }) => name),
    replies: retainedReplies.length }, { requests: retry.pending.map(({ name }) => name),
    replies: remaining.length, coordinator_entries: retry.entries.length, value });
}

async function checked() {
  const artifact = elaborateGraph(loadModuleGraph(source), await auditBindings());
  const { admission } = checkedAdmission(artifact);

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
assert.ok(["native", "store-reuse", "checked", "native-retained-retry", "checked-retained-retry"].includes(mode));
const answer = mode === "checked" ? await checked()
  : mode === "checked-retained-retry" ? await checkedRetry() : native(mode);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(answer) }, readings: [] }));
