import { isDeepStrictEqual } from "node:util";
import { ledgerRuntimeBindings } from "../../../../starstream-ledger-krs/wit-bindings";
import { invokeExport } from "../../../interpret/run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { eventIdentity } from "../../../typed-ast/event";
import { guestOutcome, guestTrace, type ByteString, type RuntimeTrace } from "../handoffs/guest-transaction";
import type { InstanceEvent } from "../handoffs/interleave";
import type { TokenState } from "../token-replay/project-token";

type Input = { payment_source: ByteString; token_source: ByteString; prepare: ByteString; transfer: ByteString };
type Guest = { resources: { tokens: Record<string, TokenState> } };
type Emission = RuntimeTrace["application_events"][number];

function count(storage: Record<string, unknown>) {
  if (Object.keys(storage).length !== 1 || typeof storage.attached !== "number") {
    throw new Error("Expected the declared token's attached count");
  }
  return storage.attached;
}

function callback(
  events: InstanceEvent[],
  emission: Emission,
  operation: "Detach" | "Attach",
  token: { id: number; index: number; module: string },
  holder: number,
) {
  const [entry, write, returned, completed] = events;
  if (events.length !== 4 || !("TokenCallbackEntered" in entry) || !("TokenWrite" in write) ||
      !("Return" in returned)) {
    throw new Error(`Expected observed ${operation} entry, write, return and completion`);
  }
  const { caller, id, index, operation: observed, utxo } = entry.TokenCallbackEntered;
  const writeValue = write.TokenWrite.value;
  const { Emit: { process, declaration, values } } = emission;
  const event = eventIdentity(declaration);
  if (observed !== operation || id !== token.id || index !== token.index || utxo !== holder ||
      write.TokenWrite.id !== id || write.TokenWrite.field !== "attached" || typeof writeValue !== "number" ||
      !isDeepStrictEqual(returned.Return.process, { Token: { id } }) || returned.Return.value !== "Unit" ||
      !isDeepStrictEqual(process, returned.Return.process) || event.module !== token.module ||
      event.name !== (operation === "Detach" ? "Detached" : "Attached") ||
      !isDeepStrictEqual(values, [writeValue])) {
    throw new Error(`The ${operation} callback did not update the loaded token and emit its count`);
  }
  const completion = { id, index, process: caller };
  const expected = operation === "Detach"
    ? { TokenDetached: { ...completion, source: utxo } }
    : { TokenAttached: { ...completion, destination: utxo } };
  if (!isDeepStrictEqual(completed, expected)) throw new Error(`The ${operation} callback did not commit`);
  const fields = { token: index, holder: utxo, count: writeValue };
  return operation === "Detach" ? { Detach: fields } : { Attach: fields };
}

function extend(source: ByteString, extension: ByteString, prefix = ""): ByteString {
  const bytes = Buffer.concat([Buffer.from(prefix), Buffer.from(source.$hex, "hex"), Buffer.from("\n"), Buffer.from(extension.$hex, "hex")]);
  return { $hex: bytes.toString("hex") };
}

async function observe({ payment_source, token_source, prepare, transfer: transferSource }: Input) {
  const entry_path = "pay_to_public_key.star";
  const tokenModule = "token_attach.star";
  const artifact = elaborateGraph(await loadFixtureGraph({
    source: extend(payment_source, prepare), entry_path, workspace: true,
    fixture_paths: [tokenModule], fixture_sources: [extend(token_source, transferSource, "contract;\n\n")],
  }), ledgerRuntimeBindings());
  const id = 5;
  const tokenHandle = { TokenHandle: { id } };
  const declaration = { Declared: { module: tokenModule, kind: "Token", name: "MyToken" } };
  const setup = invokeExport(artifact, {
    contract: entry_path, name: "prepare_transfer", arguments: [tokenHandle],
    tokens: [{ Declared: { id, declaration, storage: { attached: 0 }, owner: "Detached" } }],
  });
  const setupOutcome = guestOutcome(setup);
  if (!("Returned" in setupOutcome)) throw new Error("Transfer setup did not return");
  const { Declared: saved } = (setup.cells.guest as Guest).resources.tokens[id];
  if (saved.owner === "Detached") throw new Error("Setup did not attach the token");
  const originalOwner = saved.owner.Attached.utxo;
  const inputs = Object.entries(setupOutcome.Returned.resources).flatMap(([handle, state]) => {
    if (!("Live" in state)) return [];
    const { methods: _, ...checkpoint } = state.Live;
    return [{ Snapshot: { id: Number(handle), ...checkpoint } }];
  });
  const original = inputs.find(({ Snapshot }) => Snapshot.id === originalOwner);
  const destination = inputs.find(({ Snapshot }) => Snapshot.id !== originalOwner);
  if (inputs.length !== 2 || !original || !destination) throw new Error("Expected an original and a destination holder");
  const transfer = invokeExport(artifact, {
    contract: tokenModule, name: "transfer_loaded",
    arguments: [tokenHandle, ...[original, destination].map(({ Snapshot }) => ({
      Handle: { id: Snapshot.id, resource: Snapshot.resource },
    }))],
    hydrated: inputs,
    tokens: [{ Declared: { id, declaration: saved.declaration, storage: saved.storage, owner: saved.owner } }],
  });
  const outcome = guestOutcome(transfer);
  if (!("Returned" in outcome)) throw new Error(`Loaded token transfer did not return: ${JSON.stringify(outcome)}`);

  const trace = guestTrace(transfer);
  const load = trace.instance_events.find((event) => "DeclaredTokenLoaded" in event)?.DeclaredTokenLoaded;
  const { Declared: final } = (transfer.cells.guest as Guest).resources.tokens[id];
  if (!load || !isDeepStrictEqual(load, { id, index: saved.index, declaration: saved.declaration,
      storage: saved.storage, owner: saved.owner }) ||
      final.index !== load.index || !isDeepStrictEqual(final.declaration, load.declaration) ||
      final.owner === "Detached" || final.owner.Attached.utxo !== destination.Snapshot.id) {
    throw new Error("Transfer did not preserve the token identity and move it to the new holder");
  }
  const steps = trace.instance_events.filter((event) =>
    "TokenCallbackEntered" in event || "TokenWrite" in event || "TokenDetached" in event || "TokenAttached" in event ||
    ("Return" in event && "Token" in event.Return.process));
  const emissions = trace.application_events;
  if (steps.length !== 8 || emissions.length !== 2) throw new Error("Expected two callbacks and two application events");
  const token = { id: load.id, index: load.index, module: load.declaration.Declared.module };
  const callbacks = [
    callback(steps.slice(0, 4), emissions[0], "Detach", token, originalOwner),
    callback(steps.slice(4), emissions[1], "Attach", token, final.owner.Attached.utxo),
  ];
  const token_final = count(final.storage);
  if (callbacks[1].Attach?.count !== token_final) throw new Error("Callback and final token storage disagree");
  return {
    token_initial: count(load.storage),
    token_final,
    initial_owner: originalOwner,
    final_owner: final.owner.Attached.utxo,
    callbacks,
  };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
console.log(JSON.stringify({ end: "final", cells: await observe(inputs), readings: [] }));
