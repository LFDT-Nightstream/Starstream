import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { ledgerRuntimeBindings } from "../../../../starstream-ledger-krs/wit-bindings";
import { invokeExport } from "../../../interpret/run";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { capturedCheckpoint, guestOutcome, guestTrace, logicalReplayEncoding, type ByteString } from "../handoffs/guest-transaction";
import { runInterleaver, stringifyInterleaverJson } from "../handoffs/interleave";
import { projectTokenReplay, type TokenState } from "../token-replay/project-token";

export type LoadedReplayInput = { payment_source: ByteString; token_source: ByteString; extension: ByteString };
export type MixedReplayInput = LoadedReplayInput & { mint_source: ByteString };
type Guest = { resources: { tokens: Record<string, TokenState> } };
type Word = number | bigint;
type InputToken = { owner: number; storage: Word[] };
type OutputToken = InputToken & { token: number };

export async function interleaveLoadedGuest(
  { payment_source, token_source, extension }: LoadedReplayInput,
  { script, mintSource, replies = [], verify = false }: {
    script: string;
    mintSource?: ByteString;
    replies?: Parameters<typeof invokeExport>[1]["replies"];
    verify?: boolean;
  },
) {
  const program = [payment_source, mintSource ?? { $hex: "" }, extension]
    .map(({ $hex }) => Buffer.from($hex, "hex").toString("utf8")).join("\n");
  const entry_path = "pay_to_public_key.star";
  const tokenModule = "token_attach.star";
  const graph = await loadFixtureGraph({
    source: { $hex: Buffer.from(program).toString("hex") }, entry_path, workspace: true,
    fixture_paths: [tokenModule], fixture_sources: [token_source],
  });
  const artifact = elaborateGraph(graph, ledgerRuntimeBindings());
  const loadedId = 5;
  const tokenDeclaration = { Declared: { module: tokenModule, kind: "Token", name: "MyToken" } };
  const tokenHandle = { TokenHandle: { id: loadedId } };
  const setup = invokeExport(artifact, {
    contract: entry_path, name: "send_single_token",
    arguments: [{ Record: { fields: [17] } }, tokenHandle],
    tokens: [{ Declared: { id: loadedId, declaration: tokenDeclaration, storage: { attached: 0 }, owner: "Detached" } }],
  });
  const { handle, checkpoint } = capturedCheckpoint(setup);
  const { Declared: prior } = (setup.cells.guest as Guest).resources.tokens[loadedId];
  if (prior.owner === "Detached" || prior.owner.Attached.utxo !== handle) {
    throw new Error("Setup did not attach the prior token to the payment output");
  }
  const { methods: _, ...state } = checkpoint;
  const end = invokeExport(artifact, {
    contract: entry_path, name: script,
    arguments: [{ Handle: { id: handle, resource: checkpoint.resource } }, tokenHandle],
    hydrated: [{ Snapshot: { id: handle, ...state } }],
    tokens: [{ Declared: { id: loadedId, declaration: prior.declaration, storage: prior.storage, owner: prior.owner } }],
    replies,
  });
  const outcome = guestOutcome(end);
  if (end.class !== "finished" || !("Returned" in outcome)) {
    throw new Error(`${script} guest did not return (${end.reason ?? end.class} ${JSON.stringify(outcome)})`);
  }
  const checkpoints = new Map(Object.entries(outcome.Returned.resources).flatMap(([id, value]) =>
    "Live" in value ? [[Number(id), value.Live] as const] : []));
  const projected = projectTokenReplay(
    guestTrace(end).instance_events, checkpoints, (end.cells.guest as Guest).resources.tokens,
    logicalReplayEncoding(), "transaction",
  );
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const replay = runInterleaver(oracle, projected, verify);
  if (!isDeepStrictEqual(replay.statement.signers.map(BigInt), projected.required_signers)) {
    throw new Error("Interleaved signer set differs from the observed guest assertions");
  }
  return replay;
}

export async function replayMixedGuest(inputs: MixedReplayInput) {
  const replay = await interleaveLoadedGuest(inputs, {
    script: "mint_after_input", mintSource: inputs.mint_source, verify: true,
  });
  if (replay.replay.outcome !== "verified") {
    throw new Error(`Mixed-token transaction failed Quint replay (${replay.replay.reason ?? replay.replay.outcome})`);
  }
  return replay;
}

if (import.meta.main) {
  const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: MixedReplayInput };
  if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
  const replay = await replayMixedGuest(inputs);
  const cells = {
    input_tokens: (replay.statement.input_tokens as InputToken[]).map((input) => ({ Input: input })),
    output_tokens: (replay.statement.output_tokens as OutputToken[]).map(({ token, owner, storage }) =>
      ({ Output: { id: token, owner, storage } })),
    token_processes: replay.tokens,
    replayed: true,
  };
  console.log(stringifyInterleaverJson({ end: "final", cells, readings: [] }));
}
