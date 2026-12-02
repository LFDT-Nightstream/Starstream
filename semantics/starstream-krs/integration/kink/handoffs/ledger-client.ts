import { join } from "node:path";
import { packageDirectory, runDefinition } from "../../../krs-run";
import type { ByteString, Snapshot } from "./guest-transaction";

const ledger = join(packageDirectory, "../starstream-ledger-krs/Cargo.toml");

type ClientState = {
  genesis?: readonly Snapshot[];
  transactions?: readonly (readonly [ByteString, readonly Snapshot[]])[];
  requiredSigners?: readonly bigint[];
};

export type TransactionReference = { Transaction: { digest: ByteString; index: number } };
type Reference = TransactionReference | { Genesis: { index: number } };
type BoundInput = { Hydrated: { reference: Reference; handle: number; snapshot: Snapshot } };
type GuestOutput = { Observed: { handle: number; snapshot: Snapshot } };
type ApplicationEvent = { Event: { abi: string; name: string; payload: ByteString } };
type Assembled = { inputs: Reference[]; outputs: Snapshot[]; events: ApplicationEvent[] };

export function assembleLedgerTransaction(inputs: BoundInput[], outputs: GuestOutput[], events: ApplicationEvent[] = []) {
  const end = runLedger({ Assemble: { inputs, outcome: { Returned: { outputs, events } } } });
  const result = end.cells.result as { Assembled?: Assembled } | undefined;
  if (end.class !== "finished" || !result?.Assembled) {
    throw new Error(`Ledger assembly failed (${end.reason ?? end.class})`);
  }
  return result.Assembled;
}

export function runLedger(program: unknown, { genesis = [], transactions = [], requiredSigners = [] }: ClientState = {}) {
  return runDefinition("starstream-ledger-krs", "client", "--manifest-path", ledger,
    "--input", `PGM=${JSON.stringify(program)}`,
    "--input", `GENESIS=${JSON.stringify(genesis)}`,
    "--input", `TRANSACTIONS=${JSON.stringify(transactions)}`,
    "--input", `REQUIRED_SIGNERS=${JSON.stringify(requiredSigners.map((key) => ({ $int: key.toString() })))}`);
}
