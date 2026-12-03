import { join } from "node:path";

export const target = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const selectors = ["rpc_get_utxo_wit", "publish_unsupported_utxo_method"] as const;
export const generated = join(import.meta.dir, "generated");
export const checkedMethods = join(import.meta.dir, "../../../starstream-krs/typecheck/kink/ledger-public-methods");

export type NativeObservation =
  | { outcome: "derived"; instance: string; wit: string; encoded_length: number }
  | { outcome: "rejected"; native_error: string };

export type Capture = NativeObservation & {
  selector: (typeof selectors)[number];
  target: string;
  source_sha256: string;
  component_sha256: string;
};

export function sha256(bytes: Uint8Array): string {
  return new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
}
