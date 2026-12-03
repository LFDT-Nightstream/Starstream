import { join } from "node:path";
import { packageDirectory, runDefinition } from "../../../krs-run";
import type { ByteString, Snapshot } from "./guest-transaction";

const ledger = join(packageDirectory, "../starstream-ledger-krs/Cargo.toml");

type ClientState = {
  transactions?: readonly (readonly [ByteString, readonly Snapshot[]])[];
  requiredSigners?: readonly bigint[];
};

export type TransactionReference = { Transaction: { digest: ByteString; index: number } };
type BoundInput = { Hydrated: { reference: TransactionReference; handle: number; snapshot: Snapshot } };
type GuestOutput = { Observed: { handle: number; snapshot: Snapshot } };
type ApplicationEvent = { Event: { abi: string; name: string; payload: ByteString } };
type Assembled = { inputs: TransactionReference[]; outputs: Snapshot[]; events: ApplicationEvent[] };

export function assembleLedgerTransaction(inputs: BoundInput[], outputs: GuestOutput[], events: ApplicationEvent[] = []) {
  const end = runLedger({ Assemble: { inputs, outcome: { Returned: { outputs, events } } } });
  const result = end.cells.result as { Assembled?: Assembled } | undefined;
  if (end.class !== "finished" || !result?.Assembled) {
    throw new Error(`Ledger assembly failed (${end.reason ?? end.class})`);
  }
  return result.Assembled;
}

export function runLedger(program: unknown, { transactions = [], requiredSigners = [] }: ClientState = {}) {
  return runDefinition("starstream-ledger-krs", "client", "--manifest-path", ledger,
    "--input", `PGM=${JSON.stringify(program)}`,
    "--input", `TRANSACTIONS=${JSON.stringify(transactions)}`,
    "--input", `REQUIRED_SIGNERS=${JSON.stringify(requiredSigners.map((key) => ({ $int: key.toString() })))}`);
}
