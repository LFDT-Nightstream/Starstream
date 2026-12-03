import assert from "node:assert/strict";
import { join, resolve } from "node:path";

export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const repository = resolve(import.meta.dir, "../../../../../..");
export const executable = "starstream-pinned-attached-detach-replay-probe";
export const nativeOracle = Bun.env.STARSTREAM_ATTACHED_DETACH_TRACE_ORACLE ??
  join(import.meta.dir, "../../handoffs/native-ledger-oracle/target/debug", executable);

type Bytes = { $hex: string };
type Input = {
  source: Bytes;
  entry_path: string;
  fixture_paths: string[];
  fixture_sources: Bytes[];
  workspace: boolean;
};

const hashes = [
  "bf29d50d94d7a39ac41577ff756110ea330f5dad728cd30b85ec3d0ee7ef0f62",
  "7f7c2675fb39d4a710badadda571ad996a57f4020cceccd568509ed5d307ee5e",
  "c7a1a46cecf32c17bc20139f5eb4f5ed04cda361d1e8c9eb6e6e52aa8d78b84e",
  "deb9f01f1f00a9a33328ed8dc3a86d0c9689aa27979a8fff2e1e6154aa9469fe",
];
export const sha256 = (bytes: Uint8Array) => new Bun.CryptoHasher("sha256").update(bytes).digest("hex");

export function fixture(inputs: Input) {
  assert.equal(inputs.entry_path, "pay_to_public_key.star");
  assert.deepEqual(inputs.fixture_paths, ["token_attach.star", "prepare.star", "transfer.star"]);
  assert.equal(inputs.workspace, false);
  const [payment_source, token_source, prepare, transfer] = [inputs.source, ...inputs.fixture_sources];
  assert.deepEqual([inputs.source, ...inputs.fixture_sources].map(({ $hex }) =>
    sha256(Buffer.from($hex, "hex"))), hashes);
  return { payment_source, token_source, prepare, transfer };
}
