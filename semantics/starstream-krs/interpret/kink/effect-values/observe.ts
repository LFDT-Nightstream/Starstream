import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { readFixtures, revision, test } from "./fixtures";

import { flatten, flatRoot, type ScalarType } from "./flat-root";
type Effect = { Abi: { abi: string; name: string } };
type CheckedEffect = { effect: Effect; parameters: { Parameter: { ty: ScalarType } }[]; result: ScalarType };
type CheckedStorage = { Field: { name: string; ty: ScalarType } };
type Definition = { Effect?: CheckedEffect; Utxo?: { name: string; fields: CheckedStorage[] } };
type ProgramGraph = { Modules: { modules: { Module?: { id: string; program: {
  Definitions: { definitions: Definition[] };
} } }[] } };
type EffectArguments = { effect: Effect; arguments: unknown[] };
type EffectResult = { effect: Effect; ty: ScalarType; value: unknown };
type GuestEvent = {
  RaiseEffect?: EffectArguments; EnterEffect?: EffectArguments;
  ReturnEffect?: EffectResult; ResumeEffect?: EffectResult;
};
type Prepared = {
  id: string;
  pinned: { revision: string; test: string; selector: string };
  source_sha256: string;
  checkpoint: string;
  program: ProgramGraph;
  guest_outcome: { Returned?: { ty: string; resources: Record<string, { Live?: {
    resource: { Declared: { module: string; kind: string; name: string } };
    storage: Record<string, unknown>;
  } }> } };
  guest: { trace: { instance_events: GuestEvent[] } };
};

const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const protocol = "kink-implementation/6";
const sha256 = (data: string | ArrayBufferView) => new Bun.CryptoHasher("sha256").update(data).digest("hex");

function native(mode: string, inputs: unknown): string {
  const observed = Bun.spawnSync([oracle, mode], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs })), stdout: "pipe", stderr: "pipe",
  });
  if (observed.exitCode !== 0) throw new Error(observed.stderr.toString());
  return observed.stdout.toString();
}

const request = await Bun.stdin.json() as { protocol: string; inputs: { source: { $hex: string }; script: string } };
if (request.protocol !== protocol || request.inputs.script !== "main") throw new Error("Unexpected KINK request");
const source = Buffer.from(request.inputs.source.$hex, "hex");
const fixture = readFixtures().find((item) => source.equals(Buffer.from(item.source)));
if (!fixture) throw new Error("Expected an exact pinned effect-values fixture");
if (Bun.argv[2] === "--native") {
  console.log(native("--effect-values", request.inputs));
} else {
  const prepared = join(import.meta.dir, "generated");
  const data = parseExactJson(await Bun.file(join(prepared, `${fixture.id}.json`)).text()) as Prepared;
  if (!/^[0-9a-f]{64}$/.test(data.checkpoint)) throw new Error("Invalid preparation checkpoint");
  const stamp = await Bun.file(join(prepared, `${data.checkpoint}.definitions.json`)).text();
  if (data.id !== fixture.id || data.pinned.revision !== revision || data.pinned.test !== test ||
      data.pinned.selector !== fixture.selector || data.source_sha256 !== sha256(source) ||
      data.checkpoint !== sha256(stamp)) throw new Error(`Stale effect values receipt for ${fixture.id}`);

  const module = data.program.Modules.modules.find(({ Module }) => Module?.id === `${fixture.id}.star`)?.Module;
  if (!module) throw new Error("Expected the checked entry module");
  const definitions = module.program.Definitions.definitions;
  const declaredEffects = definitions.flatMap(({ Effect }) => Effect ? [Effect] : []);
  if (declaredEffects.length !== 1) throw new Error("Expected one checked effect signature");
  const checked = declaredEffects[0];
  const signature = { parameters: checked.parameters.map(({ Parameter }) => Parameter.ty), result: checked.result };
  const identity = (effect: Effect) => {
    if (effect.Abi.abi !== checked.effect.Abi.abi || effect.Abi.name !== checked.effect.Abi.name) {
      throw new Error("Unexpected instance-event effect identity");
    }
    return { $hex: sha256(`${effect.Abi.abi}#${effect.Abi.name}`) };
  };

  const steps = data.guest.trace.instance_events.flatMap((event) => {
    const args = event.RaiseEffect ?? event.EnterEffect;
    if (args) {
      if (args.arguments.length !== signature.parameters.length) throw new Error("Wrong event argument count");
      return [{ kind: event.RaiseEffect ? "Raise" : "Enter", effect: identity(args.effect),
        values: args.arguments.map((value, index) => flatten(signature.parameters[index], value)) }];
    }
    const result = event.ReturnEffect ?? event.ResumeEffect;
    if (!result) return [];
    identity(result.effect);
    if (result.ty !== signature.result) throw new Error("Wrong runtime effect result type");
    return [{ kind: event.ReturnEffect ? "Return" : "Resume", effect: undefined, values: [flatten(result.ty, result.value)] }];
  });
  if (steps.map(({ kind }) => kind).join(",") !== "Raise,Enter,Return,Resume") {
    throw new Error("Unexpected guest effect sequence");
  }
  const effectSteps = steps.map(({ kind, effect, values }) => ({
    [kind]: { effect, root: flatRoot(values), handled: kind === "Return" ? true : undefined },
  }));

  const outcome = data.guest_outcome.Returned;
  if (outcome?.ty !== "Unit") throw new Error("Expected the main export to finish with unit");
  const finalStorage = Object.values(outcome.resources).flatMap(({ Live }) => {
    const resource = Live?.resource.Declared;
    const declaration = resource && definitions.find(({ Utxo }) => Utxo?.name === resource.name)?.Utxo;
    if (!Live || !resource || resource.module !== module.id || resource.kind !== "Utxo" || !declaration) {
      throw new Error("Expected a live resource with a checked storage layout");
    }
    const fields = Object.entries(Live.storage);
    if (fields.length !== declaration.fields.length) throw new Error("Wrong checkpoint storage shape");
    return fields.map(([name, value]) => {
      const field = declaration.fields.find(({ Field }) => Field.name === name)?.Field;
      if (name !== "answer" || field?.ty !== "U64") throw new Error("Unexpected effect fixture storage");
      return { Field: { name, value: JSON.rawJSON(flatten(field.ty, value).bits) } };
    });
  });
  console.log(JSON.stringify({ end: "final", cells: { signature: { Signature: signature }, effect_steps: effectSteps,
    final_storage: finalStorage }, readings: [] }));
}
