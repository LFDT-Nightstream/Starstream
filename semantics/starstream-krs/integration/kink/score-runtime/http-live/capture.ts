import { deepStrictEqual, strictEqual } from "node:assert/strict";
import { bytes, encodeSnapshot, normalizeSnapshot, transaction, type Snapshot } from "../../handoffs/ledger-snapshot";
export { bytes, decimal, encodeSnapshot, methodSet, normalizeSnapshot, outputInput, transaction, type Bytes, type Output, type OutputReference, type WireInt } from "../../handoffs/ledger-snapshot";

export const rejections = {
  missing_nonce: "nonce-missing", duplicate_input: "input-duplicate", reused_nonce: "nonce-too-low",
  spent_input: "input-not-found", missing_continuation: "output-input-not-found", changed_instance: "output-coroutine-mismatch",
} as const;

export type Rejection = keyof typeof rejections;
export type Capture = {
  setup: string;
  setup_outputs: [Snapshot, Snapshot];
  created: Snapshot;
  account: string;
  published: string;
  continued: string;
  required_signers: [];
  getters: [string, string];
  first_setup_tip_absent: boolean;
  new_output_is_tip: boolean;
  continued_setup_tip_moved: boolean;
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
  const { setup, setup_outputs: [s0, s1], created, account, published, continued, required_signers } = capture;
  deepStrictEqual(required_signers, []);
  strictEqual(s0.input, null);
  strictEqual(s1.input, null);
  strictEqual(created.input, null);
  return {
    heights: { created: capture.new_height, continued: capture.final_height },
    submissions: {
      setup: {
        digest: setup, inputs: [], outputs: [s0, s1].map(snapshot => normalizeSnapshot(encodeSnapshot(snapshot))),
        events: [], nonces: [[bytes(account), 3]], required_signers,
      },
      created: {
        digest: published, inputs: [transaction(setup, 0)], outputs: [normalizeSnapshot(encodeSnapshot(created))],
        events: [], nonces: [[bytes(account), 4]], required_signers,
      },
      continued: {
        digest: continued, inputs: [transaction(setup, 1)], outputs: [normalizeSnapshot(encodeSnapshot({ ...created, input: 0 }))],
        events: [], nonces: [[bytes(account), 5]], required_signers,
      },
    },
    latest: {
      setup0: capture.first_setup_tip_absent ? null : transaction(setup, 0),
      created: capture.new_output_is_tip ? transaction(published) : null,
      setup1: capture.continued_setup_tip_moved ? transaction(continued) : null,
    },
    getters: [
      { reference: transaction(setup, 1), snapshot: normalizeSnapshot(encodeSnapshot(s1)), result: capture.getters[0] },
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
    reused_nonce: `nonce of \`${account}\` must be higher than 4, got 4`,
    spent_input: "input not found",
    missing_continuation: "output continues input 1, which does not exist",
    changed_instance: "output continues input 0 with a different contract or instance",
  });
  return rejections;
}
