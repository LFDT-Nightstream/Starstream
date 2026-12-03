import { strictEqual } from "node:assert/strict";
import { exactQuantity, type Bytes, type Quantity } from "./funding/account-inputs";

export type NativeBlock =
  { Funded: { account: string; nonce: number; amount: string } } |
  { Published: { digest: string } };
export type Block =
  { Funded: { account: Bytes; nonce: Quantity; amount: Quantity } } |
  { Published: { digest: Bytes } } |
  { Submitted: { digest: Bytes } };

export function blocksFromNative(history: NativeBlock[], height: number): Block[] {
  strictEqual(history.length, height);
  return history.map((action): Block => {
    if ("Funded" in action) {
      const { account, nonce, amount } = action.Funded;
      return { Funded: { account: { $hex: account }, nonce, amount: exactQuantity(amount) } };
    }
    return { Published: { digest: { $hex: action.Published.digest } } };
  });
}

type Literal = number | string | Literal[] | { [key: string]: Literal };

function inline(value: Literal): string {
  if (Array.isArray(value)) return "[" + value.map(inline).join(", ") + "]";
  if (typeof value === "object") {
    return "{ " + Object.entries(value).map(([key, field]) => JSON.stringify(key) + " = " + inline(field)).join(", ") + " }";
  }
  return JSON.stringify(value);
}

export function blockInputs(history: NativeBlock[], height: number): string {
  return "BLOCKS = " + inline(blocksFromNative(history, height));
}
