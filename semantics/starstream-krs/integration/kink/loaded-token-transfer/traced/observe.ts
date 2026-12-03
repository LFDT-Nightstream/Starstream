import assert from "node:assert/strict";
import { join } from "node:path";
import { fixture, nativeOracle } from "./fixture";

type Callback = { token: number; holder: number; count: number };
type Transfer = {
  initial_owner: number;
  final_owner: number;
  token_initial: number;
  token_final: number;
  callbacks: ({ Detach: Callback } | { Attach: Callback })[];
};
type EventBlock = { absorb: boolean; leading_constant: number | null };
type Binding = {
  name: string; module?: string; entry: EventBlock[]; exit: EventBlock[] | null;
};
type Refusal = { stage: string; accepted?: boolean; error?: string; kind?: string };
type Capture = Transfer & {
  distinct_coordinator: boolean;
  captured: Refusal | { entry: number[]; traces: { event: string }[][]; result: Refusal };
  token_bindings: { imports: Binding[]; exports: Binding[] };
};

function prefix(transfer: Transfer) {
  return {
    initial_owner: transfer.initial_owner,
    final_owner: transfer.final_owner,
    token_initial: transfer.token_initial,
    token_final: transfer.token_final,
    callbacks: transfer.callbacks.map(operation => {
      const key = "Detach" in operation ? "Detach" : "Attach";
      const { token, holder, count } = "Detach" in operation ? operation.Detach : operation.Attach;
      return { [key]: { token, holder, count } };
    }),
  };
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Parameters<typeof fixture>[0];
};
assert.equal(protocol, "kink-implementation/6");
const stdin = Buffer.from(JSON.stringify({ protocol, inputs: fixture(inputs) }));
const mode = Bun.argv[2];
assert.ok(["same-instance", "distinct-coordinator", "native-prefix", "krs-prefix"].includes(mode));
const distinct = mode === "distinct-coordinator";
const command = mode === "krs-prefix" ? ["bun", join(import.meta.dir, "../observe-krs.ts")]
  : distinct ? [nativeOracle, "--distinct-coordinator"] : [nativeOracle];
const result = Bun.spawnSync(command, { stdin });
assert.equal(result.exitCode, 0, result.stderr.toString());
const reply = JSON.parse(result.stdout.toString()) as { end: string; cells: Capture };
assert.equal(reply.end, "final");
const cells = reply.cells;
if (mode !== "krs-prefix") assert.equal(cells.distinct_coordinator, distinct);

let observation: unknown;
if (mode === "krs-prefix" || mode === "native-prefix") {
  observation = prefix(cells);
} else if (distinct && "result" in cells.captured) {
  const { result, traces, entry } = cells.captured;
  observation = { ...result, entry, process_events: traces.map(history => history.map(({ event }) => event)) };
} else {
  const detach = (binding: Binding) => binding.name === "[method]token.detach"
    || binding.name.endsWith("#[method]token.detach");
  const blocks = ({ name, entry, exit }: Binding) => ({ name, entry, exit });
  observation = {
    refusal: cells.captured,
    detach_import: cells.token_bindings.imports.filter(detach).map(blocks),
    detach_export: cells.token_bindings.exports.filter(detach).map(blocks),
  };
}
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
