// State transport between the submit and read facets. The submit result is the
// sole source of the next state, even when the model rejects the transaction.
import { join } from "node:path";
import { runDefinition } from "../starstream-krs/krs-run";
import adminKey from "./kink/submit/cases/admin-key.json";

type Bytes = { $hex: string };
type Assembled = {
  inputs: readonly unknown[];
  outputs: readonly unknown[];
  events: readonly unknown[];
  required_signers?: readonly unknown[];
};
type LedgerState = {
  account_nonces: [Bytes, unknown][];
  blocks: unknown[];
  live: [unknown, unknown][];
  published: [Bytes, unknown][];
  tips: [unknown, unknown][];
};

export function runLedgerDefinition(facet: "submit" | "read" | "funding" | "publication", inputs: Record<string, unknown>) {
  const args = Object.entries(inputs).flatMap(([key, value]) => ["--input", key + "=" + JSON.stringify(value)]);
  return runDefinition("starstream-ledger-krs", facet, "--manifest-path", join(import.meta.dir, "Cargo.toml"), ...args);
}

export class LedgerSession {
  state: LedgerState;

  constructor(readonly genesis: readonly unknown[], readonly admin: Bytes = adminKey) {
    const refs = genesis.map((_, index) => ({ Genesis: { index } }));
    this.state = {
      live: refs.map((ref, i) => [ref, { Unspent: { coroutine: ref, output: genesis[i] } }]),
      tips: refs.map(ref => [ref, ref]),
      account_nonces: [],
      blocks: [],
      published: [],
    };
  }

  // The caller supplies the digest and authenticated nonce. Preserve the
  // signers the client actually requires, including unsupported requests.
  submit(assembled: Assembled, digest: Bytes, nonce: number | bigint) {
    if (typeof nonce === "number" && !Number.isSafeInteger(nonce)) throw new Error("Expected exact nonce");
    const { inputs, outputs, events, required_signers = [] } = assembled;
    const { live, tips, account_nonces, published, blocks } = this.state;
    const end = runLedgerDefinition("submit", {
      PGM: { Submit: {
        digest, inputs, outputs, events, required_signers,
        nonces: [[this.admin, { $int: String(nonce) }]],
      } },
      LIVE: live, TIPS: tips, ACCOUNT_NONCES: account_nonces, PUBLISHED: published, BLOCKS: blocks,
      SIGNERS: [this.admin], ADMIN: this.admin,
    });
    if (end.class !== "finished" && end.class !== "refused") throw new Error("Incomplete submission: " + end.class);
    const cells = end.cells;
    for (const key of Object.keys(this.state)) {
      // The end-state encoder renders an empty map as {} even for structured
      // keys. Once populated, these maps use arrays of key/value pairs.
      const value = cells[key];
      if (key !== "blocks" && value && typeof value === "object" && !Array.isArray(value)
          && Object.keys(value).length === 0) cells[key] = [];
      if (!Array.isArray(cells[key])) throw new Error("Missing ledger state cell " + key);
    }
    const next = cells as LedgerState;
    this.state = {
      live: next.live, tips: next.tips, published: next.published,
      account_nonces: next.account_nonces, blocks: next.blocks,
    };
    return end;
  }

  read(request: unknown) {
    return runLedgerDefinition("read", { PGM: request, GENESIS: this.genesis, TRANSACTIONS: this.state.published, LIVE: this.state.live });
  }
}
