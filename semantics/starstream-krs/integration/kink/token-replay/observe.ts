import { join } from "node:path";
import { ledgerRuntimeBindings } from "../../../../starstream-ledger-krs/wit-bindings";
import { invokeExport } from "../../../interpret/run";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { guestOutcome, guestTrace, logicalReplayEncoding, type ByteString, type Checkpoint } from "../handoffs/guest-transaction";
import { InterleaverRejection, checkCapturedReplay, parseInterleaverJson, runInterleaver, stringifyInterleaverJson, type ReplayCapture } from "../handoffs/interleave";
import { projectTokenReplay, type TokenState } from "./project-token";

type InputToken = { owner: number; storage: (number | bigint)[] };
type OutputToken = InputToken & { token: number };
type Capture = ReplayCapture & {
  statement: ReplayCapture["statement"] & {
    input_tokens: InputToken[];
    output_tokens: OutputToken[];
  };
};
export type MintReplayInput = { source: ByteString; extension: ByteString; script: string };

const handoffOracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const interleaveOracle = Bun.env.STARSTREAM_NATIVE_ORACLE ??
  join(packageDirectory, "target/debug/starstream-native-oracle");

function nativeObservation(request: { protocol: string; inputs: unknown }, mode: string) {
  const native = Bun.spawnSync([handoffOracle, mode], {
    stdin: Buffer.from(JSON.stringify(request)), stdout: "pipe", stderr: "pipe",
  });
  if (native.exitCode !== 0) throw new Error(native.stderr.toString().trim());
  return parseInterleaverJson(native.stdout.toString());
}

function cells({ statement, tokens }: Pick<Capture, "statement" | "tokens">) {
  return {
    input_tokens: statement.input_tokens.map((input) => ({ Input: input })),
    output_tokens: statement.output_tokens.map(({ token, owner, storage }) => ({ Output: { id: token, owner, storage } })),
    token_processes: tokens,
  };
}

function verifyCapture(capture: Capture) {
  const { input, result } = checkCapturedReplay(interleaveOracle, capture);
  const { replay } = result;
  if (replay.outcome !== "verified" || !replay.removed_finalization_rejected || !replay.token_finalization) {
    throw new Error(`Token replay failed to verify (${replay.reason ?? replay.outcome})`);
  }
  let extraInputOwnerRejected = false;
  try {
    runInterleaver(interleaveOracle, { ...input, input_token_owners: [...input.input_token_owners, 0] }, false);
  } catch (error) {
    if (!(error instanceof InterleaverRejection) || error.reason !== "input-token-owners") throw error;
    extraInputOwnerRejected = true;
  }
  const checks = replay.token_finalization;
  return {
    ...cells(result),
    replay: { Verified: {
      missing: checks.missing_output_rejected,
      id: checks.wrong_id_rejected,
      owner: checks.wrong_owner_rejected,
      interface: checks.wrong_interface_rejected,
      storage: checks.wrong_storage_rejected,
      extra_input_owner: extraInputOwnerRejected,
    } },
  };
}

async function captureMintGuest({ source, extension, script }: MintReplayInput) {
  const combined = Buffer.concat([Buffer.from(source.$hex, "hex"), Buffer.from("\n"), Buffer.from(extension.$hex, "hex")]);
  const entry_path = "mint-payment.star";
  const graph = await loadFixtureGraph({ source: { $hex: combined.toString("hex") }, entry_path,
    fixture_paths: [], fixture_sources: [], workspace: true });
  const artifact = elaborateGraph(graph, ledgerRuntimeBindings());
  const end = invokeExport(artifact, { contract: entry_path, name: script.replaceAll("-", "_"), arguments: [] });
  const outcome = guestOutcome(end);
  if (end.class !== "finished" || !("Returned" in outcome)) {
    throw new Error(`Mint guest did not return (${end.reason ?? end.class})`);
  }
  const checkpoints = new Map(Object.entries(outcome.Returned.resources).flatMap(([id, state]) =>
    "Live" in state ? [[Number(id), state.Live] as const] : []));
  const guest = end.cells.guest as { resources: { tokens: Record<string, TokenState> } };
  const trace = guestTrace(end);
  const projected = projectTokenReplay(trace.instance_events, checkpoints, guest.resources.tokens, logicalReplayEncoding(), "transaction");
  return { projected, checkpoints };
}

export async function replayMintGuest(input: MintReplayInput) {
  const { projected } = await captureMintGuest(input);
  const result = runInterleaver(interleaveOracle, projected, true);
  if (result.replay.outcome !== "verified" || !result.replay.token_finalization) {
    throw new Error(`KRS token replay failed to verify (${result.replay.reason ?? result.replay.outcome})`);
  }
  return result;
}

function observeGuestRecipient(checkpoints: ReadonlyMap<number, Checkpoint>) {
  if (checkpoints.size !== 1) throw new Error("Expected one checked guest payment output");
  const [payment] = checkpoints.values();
  const key = payment.storage._recipient as { Record?: { fields: unknown[] } } | undefined;
  const recipient = key?.Record?.fields[0];
  if (key?.Record?.fields.length !== 1 || typeof recipient !== "number" || !Number.isSafeInteger(recipient)) {
    throw new Error("Expected a recipient in the checked guest payment storage");
  }
  return { replay: { PaymentRecipient: { recipient } } };
}

if (import.meta.main) {
  const request = await Bun.stdin.json() as { protocol: string; inputs: MintReplayInput };
  if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
  const mode = Bun.argv[2];
  let answer;
  if (mode === "--native-recipient") {
    answer = nativeObservation(request, "--mint-payment-recipient");
  } else {
    let observed;
    if (mode === "--krs" || mode === "--krs-recipient") {
      const { projected: { instances }, checkpoints } = await captureMintGuest(request.inputs);
      const capture = nativeObservation({ protocol: request.protocol, inputs: { instances } }, "--mint-satisfiability");
      observed = mode === "--krs" ? { ...cells(capture), replay: capture.rejections } : observeGuestRecipient(checkpoints);
    } else if (mode === "--native") {
      const capture = nativeObservation(request, "--mint-satisfiability");
      observed = { ...cells(capture), replay: capture.rejections };
    } else {
      const capture = nativeObservation(request, "--capture-token-trace") as Capture;
      observed = verifyCapture(capture);
    }
    answer = { end: "final", cells: observed, readings: [] };
  }
  console.log(stringifyInterleaverJson(answer));
}
