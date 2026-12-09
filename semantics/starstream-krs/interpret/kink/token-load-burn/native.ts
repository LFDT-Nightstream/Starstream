import { deepStrictEqual, strictEqual } from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { assertU64TokenEvent } from "../token-host-mint/fixture";
import { amount, burn, entry, event, id, pinnedSource, token } from "./fixture";

type Inputs = {
  program: unknown;
  entry: string;
  invocations: [{ BurnToken: { id: number; target: typeof burn; arguments: unknown[] } }];
};
type Observation = {
  end: string;
  cells: {
    storage: { total: number };
    amount: number;
    events: { abi: string; name: string; amount: number }[];
    cleanup: {
      host_resources_empty: boolean;
      outputs_empty: boolean;
      instance_stack_empty: boolean;
      effect_stack_empty: boolean;
    };
  };
  readings: unknown[];
};

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
const target = inputs.invocations[0]?.BurnToken;
if (
  protocol !== "kink-implementation/6" || inputs.entry !== entry || inputs.invocations.length !== 1 ||
  target?.id !== id || target.arguments.length !== 0 || target.target.Declared.module !== entry ||
  target.target.Declared.kind !== "TokenBurn" || target.target.Declared.name !== burn.Declared.name
) {
  throw new Error("Expected the pinned host token burn fixture");
}
assertU64TokenEvent(inputs.program, event);
const source = { $hex: pinnedSource().toString("hex") };
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const run = Bun.spawnSync([oracle, "--token-load-burn"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: { source, total: amount } })),
  stdout: "pipe",
  stderr: "pipe",
});
if (run.exitCode !== 0) throw new Error(run.stderr.toString().trim());
const observed = parseExactJson(run.stdout.toString()) as Observation;
const { cleanup, storage, amount: returned, events } = observed.cells;
if (!cleanup.host_resources_empty || !cleanup.outputs_empty || !cleanup.instance_stack_empty || !cleanup.effect_stack_empty) {
  throw new Error(`Unexpected native cleanup ${JSON.stringify(cleanup)}`);
}
const process = { Token: { id } };
deepStrictEqual(storage, { total: amount });
strictEqual(returned, amount);
deepStrictEqual(events, [{ abi: "my-token-events", name: "test", amount }]);
const application_events = events.map(({ amount }) => ({ Emit: { process, declaration: event, values: [amount] } }));
const cells = {
  outcome: "completed",
  reason: "",
  guest_outcome: { Returned: { ty: "U64", value: returned, resources: {} } },
  invocations: [],
  guest: { k: { $seq: [] }, effect_scopes: [], trace: {
    instance_events: [
      { DeclaredTokenLoaded: { id, index: 0, declaration: token, storage, owner: "Detached" } },
      { Enter: { process, target: burn, arguments: [] } },
      { Return: { process, ty: "U64", value: returned } },
    ],
    application_events,
  } },
};
console.log(JSON.stringify({ end: observed.end, cells, readings: observed.readings }));
