import { deepEqual, equal, ok } from "node:assert/strict";
import { join } from "node:path";
import { elaborateGraph } from "../../../../typecheck/run";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { interpretProgram } from "../../../run";
import { runDefinition } from "../../../../krs-run";

const entry = "ordered_yield.star";
const artifact = elaborateGraph(loadModuleGraph(join(import.meta.dir, entry)));
const expected = [[1], [1], [2], [11], [2], [11]];
function countYields(term: unknown): number {
  if (!term || typeof term !== "object") return 0;
  return Object.entries(term).reduce((count, [name, component]) =>
    count + (name === "Yield" ? 1 : 0) + countYields(component), 0);
}
equal(countYields(artifact), 1, "The checked artifact must publish the source yield once");

type Suspension = { resource:unknown; point:number; storage:unknown; arguments:unknown[]; locals:Record<string,unknown> };
type Event = { Suspend?:{handle:number;point:number},Retire?:{handle:number} };
type End = ReturnType<typeof interpretProgram>;
function trace(end:End) {
  const guest = end.cells.guest as { trace: { application_events:{Emit:{values:unknown[]}}[]; instance_events:Event[] }};
  return { events:guest.trace.application_events.map(e=>e.Emit.values), lifecycle:guest.trace.instance_events };
}
function declaration(kind:string,name:string) { return { Declared:{ module:entry,kind,name } }; }

const sameGuest=interpretProgram(artifact,[{RunTest:{module:entry,index:0}}],entry);
equal(sameGuest.class,"finished");
equal(sameGuest.cells.outcome,"completed");
const live=trace(sameGuest);
deepEqual(live.events,expected);
const points=live.lifecycle.flatMap(event=>event.Suspend ? [event.Suspend.point] : []);
equal(points.length,2);
equal(points[0],points[1],"The same source wildcard must have one yield identity");
const ownPoint=points[0];

const initial=interpretProgram(artifact,[{ConstructResource:{target:declaration("Constructor","Holder::new"),arguments:[true]}}],entry);
equal(initial.cells.outcome,"completed");
const outcomes=initial.cells.guest_outcome as {Returned:{resources:Record<string,{Live:Suspension}>}};
const state=Object.entries(outcomes.Returned.resources);
equal(state.length,1);
const [key,{Live:snapshot}]=state[0];
const id=Number(key);
equal(snapshot.point,ownPoint);
ok(!Object.values(snapshot.locals).includes(77),"A field bound by the failed candidate leaked into the snapshot");
const hydrated={Snapshot:{ id,resource:snapshot.resource,point:snapshot.point,storage:snapshot.storage,
  arguments:snapshot.arguments,locals:snapshot.locals}};
const resumed=runDefinition("starstream-interpret","run","--input",`PGM=${JSON.stringify(artifact)}`,
  "--input",`ENTRY=${JSON.stringify(entry)}`,"--input",`HYDRATED=${JSON.stringify([hydrated])}`,
  "--input",`ACTIONS=${JSON.stringify([{CallResourceMethod:{handle:id,target:declaration("Method","Holder::finish"),arguments:[]}}])}`);
equal(resumed.class,"finished");
equal(resumed.cells.outcome,"completed");
const restored=trace(resumed);
deepEqual(restored.events,[[2],[11]]);
ok(restored.lifecycle.some(event=>event.Retire?.handle===id));
console.log(JSON.stringify({active:live.events,points,saved_locals:snapshot.locals,restored:restored.events,retired:true}));
