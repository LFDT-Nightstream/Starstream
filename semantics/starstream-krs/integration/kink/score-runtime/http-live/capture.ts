import { deepStrictEqual, strictEqual } from "node:assert/strict";
import { bytes, encodeSnapshot, genesis, normalizeSnapshot, transaction, type Snapshot } from "../../handoffs/ledger-snapshot";
export { bytes, decimal, encodeSnapshot, genesis, methodSet, normalizeSnapshot, outputInput, transaction, type Bytes, type Output, type OutputReference, type WireInt } from "../../handoffs/ledger-snapshot";

export const rejections = {
  missing_nonce: "nonce-missing", duplicate_input: "input-duplicate", reused_nonce: "nonce-too-low",
  spent_input: "input-not-found", missing_continuation: "output-input-not-found", changed_instance: "output-coroutine-mismatch",
} as const;

export type Rejection = keyof typeof rejections;
export type Capture = {
  genesis: [Snapshot, Snapshot];
  created: Snapshot;
  account: string;
  published: string;
  continued: string;
  required_signers: [];
  getters: [string, string];
  first_genesis_tip_absent: boolean;
  new_output_is_tip: boolean;
  continued_genesis_tip_moved: boolean;
  new_height: number;
  final_height: number;
  duplicate_submission: {
    digest: string; status: number; message: string; height: number; account_nonce: number;
    record_unchanged: boolean; block_unchanged: boolean; tips_unchanged: boolean;
  };
  rejections: Record<Rejection, string>;
  rejected_digests: Record<Rejection, string>;
};

export function nativeProjection(capture: Capture) {
  const { genesis: [g0, g1], created, account, published, continued, required_signers } = capture;
  deepStrictEqual(required_signers, []);
  strictEqual(g0.input, null);
  strictEqual(g1.input, null);
  strictEqual(created.input, null);
  return {
    genesis: capture.genesis.map(snapshot => normalizeSnapshot(encodeSnapshot(snapshot))),
    heights: { created: capture.new_height, continued: capture.final_height },
    submissions: {
      created: {
        digest: published, inputs: [genesis(0)], outputs: [normalizeSnapshot(encodeSnapshot(created))],
        events: [], nonces: [[bytes(account), 3]], required_signers,
      },
      continued: {
        digest: continued, inputs: [genesis(1)], outputs: [normalizeSnapshot(encodeSnapshot({ ...created, input: 0 }))],
        events: [], nonces: [[bytes(account), 4]], required_signers,
      },
    },
    latest: {
      genesis0: capture.first_genesis_tip_absent ? null : genesis(0),
      created: capture.new_output_is_tip ? transaction(published) : null,
      genesis1: capture.continued_genesis_tip_moved ? transaction(continued) : null,
    },
    getters: [
      { reference: genesis(1), snapshot: normalizeSnapshot(encodeSnapshot(g1)), result: capture.getters[0] },
      { reference: transaction(published), snapshot: normalizeSnapshot(encodeSnapshot(created)), result: capture.getters[1] },
    ],
    duplicate_submission: normalizeDuplicateSubmission(capture),
    rejections: normalizeRejections(capture.rejections, account),
  };
}

function normalizeDuplicateSubmission(capture: Capture) {
  const { digest, status, message, ...state } = capture.duplicate_submission;
  strictEqual(digest, capture.published);
  strictEqual(status, 409);
  strictEqual(/^transaction `[^`]+` already exists$/.test(message), true);
  return { digest, reason: "already-exists", ...state };
}

function normalizeRejections(observed: Capture["rejections"], account: string) {
  deepStrictEqual(observed, {
    missing_nonce: `signer \`${account}\` has no nonce`,
    duplicate_input: "duplicate input",
    reused_nonce: `nonce of \`${account}\` must be higher than 3, got 3`,
    spent_input: "input not found",
    missing_continuation: "output continues input 1, which does not exist",
    changed_instance: "output continues input 0 with a different contract or instance",
  });
  return rejections;
}
