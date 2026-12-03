import { deepEqual, equal, ok } from "node:assert/strict";
import { basename, join } from "node:path";
import { elaborateGraph } from "../../../../typecheck/run";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { interpretProgram } from "../../../run";
import { runDefinition } from "../../../../krs-run";

const path = join(import.meta.dir, "disagreements", "suspended-argument.star");
const module = basename(path);
const program = elaborateGraph(loadModuleGraph(path));
const declaration = (kind:string,name:string) => ({ Declared: { kind,module,name } });
const begin = interpretProgram(program,[{ConstructResource:{
  target:declaration("Constructor","Holder::new"),arguments:[]
}}],module);
type Live = { resource:unknown; point:number; storage:unknown; arguments:unknown[]; locals:Record<string,unknown> };
const outcome = begin.cells.guest_outcome as {Returned?:{value?:{Handle?:{id:number}}; resources:Record<string,{Live:Live}>}};
const entries = Object.entries(outcome.Returned?.resources ?? {});
if (!entries || entries.length !== 1) {
  throw Error("Expected one suspended resource: "+JSON.stringify(begin.cells.guest_outcome));
}
const [key, {Live: live}] = entries[0];
const id = Number(key);
if (!live) throw Error("Expected a live suspension");
const hydrated = {Snapshot:{
  id, resource:live.resource, point:live.point, storage:live.storage, arguments:live.arguments, locals:{$map:Object.entries(live.locals).map(([key,value])=>[Number(key),value])},
}};
const complete = runDefinition("starstream-interpret","run","--input",`PGM=${JSON.stringify(program)}`,
  "--input",`ENTRY=${JSON.stringify(module)}`,"--input",`HYDRATED=${JSON.stringify([hydrated])}`,
  "--input",`ACTIONS=${JSON.stringify([{CallResourceMethod:{
    handle:id,target:declaration("Method","Holder::finish"),arguments:[]
  }}])}`);
type Guest = { trace: {application_events:{Emit:{values:unknown[]}}[]; instance_events:unknown[]} };
const fields = (result:typeof begin) => {
  const guest = result.cells.guest as Guest;
  return { outcome:result.cells.outcome, status:result.cells.guest_outcome, application:guest.trace.application_events.map(event=>event.Emit.values),
    instance:guest.trace.instance_events };
};
const before = fields(begin);
const resumed = fields(complete);
equal(begin.class, "finished");
equal(complete.class, "finished");
equal(before.outcome, "completed");
equal(resumed.outcome, "completed");
deepEqual(before.application, [[4], [1]]);
deepEqual(resumed.application, [[2], [7], [11]]);
ok(Object.values(live.locals).includes(4), "The earlier argument must survive in the saved activation");
ok(resumed.instance.some((event) => typeof event === "object" && event !== null && "Retire" in event),
  "Resume must finish and retire the constructor");
console.log(JSON.stringify({ point: live.point, saved_locals: live.locals, before: before.application,
  resumed: resumed.application, retired: true }));
