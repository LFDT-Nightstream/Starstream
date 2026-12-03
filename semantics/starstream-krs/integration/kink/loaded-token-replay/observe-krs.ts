import { join } from "node:path";
import { ledgerRuntimeBindings } from "../../../../starstream-ledger-krs/wit-bindings";
import { invokeExport } from "../../../interpret/run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { guestOutcome, guestTrace, logicalReplayEncoding, type ByteString } from "../handoffs/guest-transaction";
import { stringifyInterleaverJson, type Step } from "../handoffs/interleave";
import { projectTokenReplay, type TokenState } from "../token-replay/project-token";

export type DetachedTokenInput = { payment_source: ByteString; token_source: ByteString; initial_count: number; recipient: number };

function verifyExecution(instances: Step[][]) {
  const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
    join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
  const request = { protocol: "kink-implementation/6", inputs: { instances } };
  const result = Bun.spawnSync([oracle, "--verify-loaded-token"], {
    stdin: Buffer.from(stringifyInterleaverJson(request)), stdout: "pipe", stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  const reply = JSON.parse(result.stdout.toString()) as { execution_replayed: boolean };
  if (!reply.execution_replayed) throw new Error("Expected the detached input execution to replay");
  return reply.execution_replayed;
}

export async function captureDetachedTokenGuest({ payment_source, token_source, initial_count, recipient }: DetachedTokenInput) {
  const entry_path = "pay_to_public_key.star";
  const tokenModule = "token_attach.star";
  const graph = await loadFixtureGraph({
    source: payment_source, entry_path, workspace: true, fixture_paths: [tokenModule], fixture_sources: [token_source],
  });
  const artifact = elaborateGraph(graph, ledgerRuntimeBindings());
  const token = {
    Declared: {
      id: 0,
      declaration: { Declared: { module: tokenModule, kind: "Token", name: "MyToken" } },
      storage: { attached: initial_count },
      owner: "Detached",
    },
  };
  const end = invokeExport(artifact, {
    contract: entry_path, name: "send_single_token", arguments: [{ Record: { fields: [recipient] } }, { TokenHandle: { id: 0 } }],
    tokens: [token],
  });
  const outcome = guestOutcome(end);
  if (end.class !== "finished" || !("Returned" in outcome)) {
    throw new Error(`Payment guest did not return (${end.reason ?? end.class} ${JSON.stringify(outcome)})`);
  }
  const checkpoints = new Map(Object.entries(outcome.Returned.resources).flatMap(([id, state]) =>
    "Live" in state ? [[Number(id), state.Live] as const] : []));
  const guest = end.cells.guest as { resources: { tokens: Record<string, TokenState> } };
  const { instance_events } = guestTrace(end);
  const projected = projectTokenReplay(
    instance_events, checkpoints, guest.resources.tokens, logicalReplayEncoding(), "execution-only",
  );
  const [attachment] = projected.attachments;
  const [output] = checkpoints.values();
  const key = output?.storage._recipient as { Record?: { fields: unknown[] } } | undefined;
  if (projected.attachments.length !== 1 || attachment.initial === undefined || checkpoints.size !== 1 ||
      key?.Record?.fields.length !== 1 || typeof key.Record.fields[0] !== "number") {
    throw new Error("Expected one loaded token attached to one payment output with a recipient");
  }
  return {
    instances: projected.instances,
    checked: artifact,
    instance_events,
    tokens: guest.resources.tokens,
    cells: {
      token_initial: attachment.initial,
      token_final: attachment.final,
      output_recipient: key.Record.fields[0],
      attachment: { Attached: attachment.target },
    },
  };
}

if (import.meta.main) {
  const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: DetachedTokenInput };
  if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
  const { instances, cells } = await captureDetachedTokenGuest(inputs);
  const execution_replayed = verifyExecution(instances);
  console.log(stringifyInterleaverJson({ end: "final", cells: { ...cells, execution_replayed }, readings: [] }));
}
