import assert from "node:assert/strict";
import { join } from "node:path";

const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ??
  join(import.meta.dir, "../../target/debug/starstream-native-oracle");

function observe(mode: string, inputs: unknown) {
  const run = Bun.spawnSync([oracle, mode], {
    stdin: Buffer.from(JSON.stringify({ protocol: "kink-implementation/6", inputs })),
  });
  if (run.exitCode !== 0) throw new Error(run.stderr.toString());
  return JSON.parse(run.stdout.toString());
}

type Input = { source: { $hex: string }; module_id: string };
type Candidate = { name: string; spelling: string };

// The native compiler reports only the first conflict. Derive all groups
// from its typed scripts and spelling function, in declaration order.
export function componentObservation({ source, module_id }: Input) {
  const text = new TextDecoder("utf-8", { fatal: true }).decode(Buffer.from(source.$hex, "hex"));
  const typed = observe("--typed", { pgm: { $text: text }, component_exports: true });
  if (typed.end !== "final") return typed;
  const checked = typed.cells.typed_program;
  const candidates = typed.cells.exports as Candidate[];
  const exports = candidates.map(({ name, spelling }) => ({
    Export: { declaration: { Declared: { module: module_id, kind: "Coordinator", name } }, spelling },
  }));
  const groups = Map.groupBy(exports, item => item.Export.spelling);
  const collisions = Array.from(groups).filter(([, group]) => group.length > 1).map(([spelling, group]) => ({
    Conflict: { spelling, declarations: group.map(({ Export: { declaration } }) => ({
      Source: { declaration, origin: "Unlocated" },
    })) },
  }));
  const component = observe("--component-wit", { source, entry_path: module_id });
  if (collisions.length) {
    assert.equal(component.end, "rejected");
    assert.match(component.message, /export name .* conflicts with previous name/);
    assert.ok(collisions.some(({ Conflict }) => component.message.includes("`" + Conflict.spelling + "`")));
  } else {
    assert.equal(component.end, "final");
    const wit: string = component.cells.wit[module_id];
    const emitted = Array.from(wit.matchAll(/^  export ([^:]+): func\(/gm), match => match[1]);
    assert.deepEqual(emitted, candidates.map(({ spelling }) => spelling));
  }
  const plan = collisions.length ? { Rejected: { collisions } } : { Ready: { exports } };
  return { end: "final", cells: { checked, plan, outcome: collisions.length ? "rejected" : "completed" }, readings: [] };
}

if (import.meta.main) {
  const request = JSON.parse(await Bun.stdin.text());
  assert.equal(request.protocol, "kink-implementation/6");
  console.log(JSON.stringify(componentObservation(request.inputs)));
}
