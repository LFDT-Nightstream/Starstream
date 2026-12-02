import assert from "node:assert/strict";
import { join } from "node:path";
import type { Checkpoint } from "../../../starstream-krs/integration/kink/handoffs/guest-transaction";
import type { Declaration, InstanceEvent, Step } from "../../../starstream-krs/integration/kink/handoffs/interleave";
import { fixture, handoff, replayEvidence } from "./workspace";

const [
  { methods },
  { logicalReplayEncoding },
  { feedFreshUtxos },
] = await Promise.all([
  import(join(handoff, "interleave.ts")),
  import(join(handoff, "guest-transaction.ts")),
  import(join(replayEvidence, "feed.ts")),
]);

type Capture = {
  digest: string;
  events: InstanceEvent[];
  resources: Record<string, { Live: Checkpoint } | { Retired: { resource: Declaration } }>;
};
type Storage = { count: number };
type Getter = "Absent" | { Storage: { storage: Storage } };
type Live = { Live: { slot: number; checkpoint: Storage; methods: string[]; getter: Getter } };
type Consumed = { Consumed: { slot: number; getter: Getter } };
type Allocation = Live | Consumed;
type Start = {
  Scan: {
    phase: "Running";
    call_stack_empty: true;
    abi_read_remaining: number;
    output_cursor: number;
    next_utxo_id: number;
    allocations: Allocation[];
  };
};
type Projection = { instances: Step[][]; input_methods: unknown[][] };

function storage(fields: Record<string, unknown>): Storage {
  assert.deepEqual(Object.keys(fields), ["count"]);
  assert.ok(typeof fields.count === "number" && Number.isSafeInteger(fields.count));
  return { count: fields.count };
}

export function variants(capture: Capture) {
  assert.equal(capture.digest, fixture.digest);
  const { events, resources } = capture;
  const last = events.at(-1);
  assert.ok(last && "Return" in last && "Coordinator" in last.Return.process);
  const encoding = logicalReplayEncoding();
  const feed = feedFreshUtxos(events, resources, encoding, methods);
  const { instances } = feed.projection as Projection;
  const ordered = events.flatMap((event) => "Create" in event ? [event.Create.handle] : []);
  assert.equal(ordered.length + 1, instances.length);

  const getterSteps = instances.slice(1).map((history) => {
    const last = history.at(-1);
    return last?.event === "get_storage" ? last : undefined;
  });
  const allocations = ordered.map((handle, slot): Allocation => {
    const state = resources[handle];
    const final = getterSteps[slot];
    const getter: Getter = final ? { Storage: { storage: storage(feed.storage(final.storage)) } } : "Absent";
    if ("Retired" in state) return { Consumed: { slot, getter } };
    return { Live: {
      slot,
      checkpoint: storage(state.Live.storage),
      methods: methods(state.Live.resource, state.Live.methods, encoding).map(feed.method),
      getter,
    } };
  });
  const start: Start = { Scan: {
    phase: "Running", call_stack_empty: true, abi_read_remaining: 0, output_cursor: 0,
    next_utxo_id: ordered.length, allocations,
  } };

  const firstLive = allocations[0];
  const middleConsumed = allocations[1];
  const firstGetter = getterSteps[0];
  assert.ok("Live" in firstLive && "Consumed" in middleConsumed && firstGetter);
  const missing = structuredClone(start);
  (missing.Scan.allocations[0] as Live).Live.getter = "Absent";
  const extra = structuredClone(start);
  (extra.Scan.allocations[1] as Consumed).Consumed.getter = firstLive.Live.getter;

  const withoutGetter = [instances[0], instances[1].slice(0, -1), ...instances.slice(2)];
  const onConsumed = [instances[0], instances[1], [...instances[2], firstGetter], ...instances.slice(3)];

  return {
    "consumed-gap": { start, projection: feed.projection },
    "missing-survivor-getter": {
      start: missing,
      projection: { ...feed.projection, instances: withoutGetter },
      nativeReason: "MissingStorageRead { process: ProcessIndex(1), remaining: 0 }",
    },
    "extra-consumed-getter": {
      start: extra,
      projection: { ...feed.projection, instances: onConsumed },
      nativeReason: "UnconsumedSteps { process: ProcessIndex(2), next_step_index: " + instances[2].length + ", remaining: 1 }",
    },
  };
}
