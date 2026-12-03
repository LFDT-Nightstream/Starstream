import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { join } from "node:path";
import { componentMethods } from "../../../../../starstream-ledger-krs/kink/rpc-interface/component-methods";
import { packageDirectory, runDefinition } from "../../../../krs-run";
import { invokeExport } from "../../../../interpret/run";
import { capturedCheckpoint, guestTrace, observeSnapshot, type Snapshot } from "../../handoffs/guest-transaction";
import { bindCompanions, type Attestation } from "./rebind-score";
import { checkCompanion } from "./check-companions";

export type Control = "missing-provider" | "wrong-provider-digest" | "missing-checked-provider";
const generated = join(import.meta.dir,"generated");

export async function dispatch(source: Uint8Array, control?: Control, dir = generated) {
  const { source_digest, consumer_digest, provider_digest, import: descriptor, consumer_members, provider_members }
    = await Bun.file(join(dir,"linked.native.json")).json() as Attestation;
  const attestation = { source_digest, consumer_digest, provider_digest, import: descriptor, consumer_members, provider_members };
  const [consumer, provider] = await Promise.all([
    Bun.file(join(dir,"artifacts","consumer.wasm")).bytes(),
    Bun.file(join(dir,"artifacts","provider.wasm")).bytes(),
  ]);
  const digest = (bytes: Uint8Array) => new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
  strictEqual(digest(source),source_digest);
  strictEqual(digest(consumer),consumer_digest);
  strictEqual(digest(provider),provider_digest);
  strictEqual(source_digest,"846dfd73eba0567c41caff7be98a47e544b15e07177d89c71f0fac0b9d4a2ff9");
  strictEqual(consumer_digest,"bd2a138403f6de2b265e41dd0e1332f43ce8a06d7c5747b5529586d768c65ca2");
  strictEqual(provider_digest,"2d20c7de85815c0a6ead182df326a94b8c0293caccbd5a5f564802d9095cfd6e");
  const ledger = join(packageDirectory,"../starstream-ledger-krs/Cargo.toml");
  const run = (facet: string, pgm: unknown, cells: Record<string, unknown> = {}) => {
    const end=runDefinition("starstream-ledger-krs",facet,"--manifest-path",ledger,
      ...Object.entries({PGM:pgm,...cells}).flatMap(([key,value])=>["--input",key+"="+JSON.stringify(value)]));
    deepStrictEqual(end.cells.k,{$seq:[]});
    return end.cells;
  };
  const policy = run("rpc-interface","Interfaces",{INSTANCES:componentMethods(provider)}).rpc as {Derived?:{instances:unknown[]}};
  ok(policy.Derived);
  const key = {$hex:provider_digest};
  const registry = (bytes:Uint8Array) => ({
    $map: [[key,{Contract:{component:{$hex:bytes.toHex()},interfaces:policy.Derived?.instances}}]],
  });
  const read = (contracts: unknown) => run("read",{GetContract:{digest:key}},{CONTRACTS:contracts}).result;
  function verifyProvider(result: unknown) {
    const component = (result as { Component?: { component: { $hex: string } } }).Component;
    if (!component) throw new Error("missing-provider");
    if (digest(Buffer.from(component.component.$hex,"hex")) !== provider_digest) throw new Error("wrong-provider-digest");
  }
  function refuse(action: () => unknown, reason: string) {
    try { action(); } catch (error) { strictEqual((error as Error).message,reason); return reason; }
    throw new Error("Expected " + reason);
  }
  const missingProvider = () => {
    const state = read({$map:[]});
    deepStrictEqual(state, {Rejected:{reason:"contract-not-found"}});
    return { stage: "provider-lookup", reason: refuse(()=>verifyProvider(state),"missing-provider") };
  };
  const wrongProvider = () => {
    const state = read(registry(consumer));
    return { stage: "provider-digest", reason: refuse(()=>verifyProvider(state),"wrong-provider-digest") };
  };
  if (control === "missing-provider") return missingProvider();
  if (control === "wrong-provider-digest") return wrongProvider();
  verifyProvider(read(registry(provider)));
  const caller = await checkCompanion(source, attestation, "consumer");
  const missingBody = () => ({
    stage: "checked-resource-link",
    reason: refuse(()=>bindCompanions(attestation,caller,undefined,"example"),"missing-checked-provider"),
  });
  if (control === "missing-checked-provider") return missingBody();
  const callee = await checkCompanion(source, attestation, "provider");
  const link = bindCompanions(attestation,caller,callee,"example");
  const end = invokeExport(link.checked,{contract:link.consumer,name:"example",arguments:[]});
  strictEqual(end.class,"finished",end.reason);
  strictEqual(end.cells.outcome,"completed",end.reason);
  const {handle,checkpoint} = capturedCheckpoint(end);
  strictEqual(checkpoint.resource.Declared.module,link.provider);
  strictEqual(checkpoint.resource.Declared.kind,"Utxo");
  const events = guestTrace(end);
  deepStrictEqual(events.application_events,[]);
  ok(!events.instance_events.some(event=>"Load" in event));
  const outputs = run("client", {
    Assemble:{inputs:[],outcome:{Returned:{
      outputs:[{Observed:{handle,snapshot:observeSnapshot(checkpoint,key,link.instance)}}],events:[],
    }}},
  }).result as {Assembled?:{inputs: unknown[]; outputs: Snapshot[]}};
  ok(outputs.Assembled,JSON.stringify(outputs));
  strictEqual(outputs.Assembled.inputs.length,0);
  strictEqual(outputs.Assembled.outputs.length,1);
  return { output: outputs.Assembled, checkpoint, events, consumer_digest };
}
