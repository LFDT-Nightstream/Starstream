import { digest as computeDigest, encodeDigest } from "./digest.ts";
import * as accountRpc from "./bindings/starstream/ledger/account.js";
import * as adminRpc from "./bindings/starstream/ledger/admin.js";
import * as blockRpc from "./bindings/starstream/ledger/block.js";
import * as contractRpc from "./bindings/starstream/ledger/contract.js";
import * as coroutineRpc from "./bindings/starstream/ledger/coroutine.js";
import * as networkRpc from "./bindings/starstream/ledger/network.js";
import * as tokenRpc from "./bindings/starstream/ledger/token.js";
import * as transactionRpc from "./bindings/starstream/ledger/transaction.js";
import type {
  CoroutineId,
  GetError,
  TokenId,
  Transaction,
  TransactionInput,
  TransactionOutput,
} from "./bindings/starstream/ledger/types.js";
import {
  encoder,
  fromFetch,
  invoke,
  InvokeError,
  pack,
  t,
  Writer,
  type InputValue,
  type Invoke,
  type Type,
} from "@bytecodealliance/wrpc";

const APPLICATION_WASM = "application/wasm";
const TEXT_PLAIN = "text/plain";

const LEDGER_UTXO_INSTANCE = "starstream:ledger/utxo";

const MAX_ERROR_BODY_SIZE = 1 << 16;

/** Parameter and result types of a function. */
export interface FuncType {
  params?: Type[];
  result?: Type;
}

type GetResult<T> =
  { kind: "ok"; value: T } | { kind: "error"; value: GetError };

/**
 * Read the body of `res`, unless it exceeds `MAX_ERROR_BODY_SIZE` bytes or
 * fails.
 */
async function readErrorBody(res: Response): Promise<string | undefined> {
  if (!res.body) {
    return "";
  }
  const reader = res.body.getReader();
  const decoder = new TextDecoder();
  let size = 0;
  let text = "";
  try {
    for (;;) {
      const { done, value } = await reader.read();
      if (done) {
        return text + decoder.decode();
      }
      size += value.byteLength;
      if (size > MAX_ERROR_BODY_SIZE) {
        await reader.cancel();
        return undefined;
      }
      text += decoder.decode(value, { stream: true });
    }
  } catch {
    return undefined;
  }
}

function unwrapRequestError(err: unknown): never {
  if (
    err instanceof InvokeError &&
    err.kind === "request" &&
    err.cause !== undefined
  ) {
    throw err.cause;
  }
  throw err;
}

function unwrapGet<T>(res: GetResult<T>, what = "request"): T | undefined {
  if (res.kind === "ok") {
    return res.value;
  }
  if (res.value.kind === "not-found") {
    return undefined;
  }
  throw new Error(`invalid ${what}: ${res.value.value}`);
}

/** Ledger accessed over the HTTP API of `starstream-ledger-node`. */
export class Ledger {
  private readonly url: string;
  private readonly fetch: typeof fetch | undefined;

  constructor(url: string | URL, options?: { fetch?: typeof fetch }) {
    const base = String(url);
    if (/[?#]/.test(base)) {
      throw new Error(
        `base URL \`${base}\` must not contain a query or fragment`,
      );
    }
    this.url = `${base.replace(/\/+$/, "")}/rpc`;
    this.fetch = options?.fetch;
  }

  private transport(url = this.url): Invoke {
    const get = this.fetch ?? fetch;
    const client = fromFetch(url, {
      fetch: async (input, init) => {
        const res = await get(input, init);
        if (!res.ok) {
          const text = await readErrorBody(res);
          throw new Error(
            `HTTP request failed with status ${res.status}${text ? `: ${text}` : ""}`,
          );
        }
        return res;
      },
      buffer: true,
    });
    return {
      async invoke(codec, instance, name, params) {
        const [results, finished] = await client
          .invoke(codec, instance, name, params)
          .catch(unwrapRequestError);
        return [results, finished.catch(unwrapRequestError)];
      },
    };
  }

  /** Get the name of the ledger network. */
  async getNetworkName(): Promise<string> {
    return networkRpc.getName(this.transport());
  }

  /** Get the number of ledger blocks. */
  async getBlockHeight(): Promise<bigint> {
    return blockRpc.getHeight(this.transport());
  }

  /** Get the signed envelopes of the block at `height`, if any. */
  async getBlock(height: bigint): Promise<Uint8Array[] | undefined> {
    return blockRpc.getBlock(this.transport(), height);
  }

  /**
   * Get every block of the ledger as a ledger state, as written by
   * `starstream ledger state export`.
   */
  async exportState(): Promise<Uint8Array> {
    const height = await this.getBlockHeight();
    const blocks: Uint8Array[][] = [];
    for (let i = 0n; i < height; i++) {
      const block = await this.getBlock(i);
      if (!block) {
        throw new Error(`block ${i} not found`);
      }
      blocks.push(block);
    }
    const w = new Writer();
    pack(encoder(t.list(t.list(t.list(t.u8)))), blocks, w);
    return w.finish();
  }

  /** Get the last nonce the ledger admin used for funding. */
  async getAdminNonce(): Promise<bigint> {
    return adminRpc.getNonce(this.transport());
  }

  /** Get the balance of the account with the Ed25519 public key `key`, if it exists. */
  async getAccountBalance(key: Uint8Array): Promise<bigint | undefined> {
    const res = await accountRpc.getBalance(this.transport(), key);
    return unwrapGet(res, "key");
  }

  /** Get the last nonce the account `key` used to publish or transact, if it exists. */
  async getAccountNonce(key: Uint8Array): Promise<bigint | undefined> {
    const res = await accountRpc.getNonce(this.transport(), key);
    return unwrapGet(res, "key");
  }

  /** Get the Wasm of the published contract with `digest`, if any. */
  async getContractWasm(digest: Uint8Array): Promise<Uint8Array | undefined> {
    const res = await contractRpc.getWasm(this.transport(), digest);
    const wasm = unwrapGet(res);
    if (!wasm) {
      return undefined;
    }
    if (!crypto.subtle) {
      console.warn(
        `\`crypto.subtle\` is unavailable, skipping validation of contract \`${encodeDigest(digest)}\``,
      );
      return wasm;
    }
    const got = await computeDigest(wasm);
    if (got.length !== digest.length || !got.every((b, i) => b === digest[i])) {
      throw new Error(
        `contract digest mismatch: expected \`${encodeDigest(digest)}\`, got \`${encodeDigest(got)}\``,
      );
    }
    return wasm;
  }

  /** Get the signed envelope the contract with `digest` was published in, if any. */
  async getContractEnvelope(
    digest: Uint8Array,
  ): Promise<Uint8Array | undefined> {
    const res = await contractRpc.getEnvelope(this.transport(), digest);
    return unwrapGet(res);
  }

  /** Get the transaction with `digest`, if any. */
  async getTransaction(digest: Uint8Array): Promise<Transaction | undefined> {
    const res = await transactionRpc.getTransaction(this.transport(), digest);
    return unwrapGet(res);
  }

  /** Get the signed envelope the transaction with `digest` was submitted in, if any. */
  async getTransactionEnvelope(
    digest: Uint8Array,
  ): Promise<Uint8Array | undefined> {
    const res = await transactionRpc.getEnvelope(this.transport(), digest);
    return unwrapGet(res);
  }

  /**
   * Get the output referenced by `output`, if any, whether or not it has been
   * spent.
   */
  async getOutput(
    output: TransactionInput,
  ): Promise<TransactionOutput | undefined> {
    const tx = await this.getTransaction(output.transaction);
    return tx?.outputs[output.index];
  }

  /** Get the unspent output at the tip of the coroutine `id`, if any. */
  async getCoroutineTip(
    id: CoroutineId,
  ): Promise<TransactionInput | undefined> {
    const res = await coroutineRpc.getTip(this.transport(), id);
    return unwrapGet(res);
  }

  /**
   * Get the ID of the coroutine holding the token `id`, if any; see
   * `getCoroutineTip` for its current output.
   */
  async getTokenCoroutine(id: TokenId): Promise<CoroutineId | undefined> {
    const res = await tokenRpc.getCoroutine(this.transport(), id);
    return unwrapGet(res);
  }

  private utxoUrl(output: TransactionInput): string {
    const query = new URLSearchParams({
      transaction: encodeDigest(output.transaction),
      index: String(output.index),
    });
    return `${this.url}?${query}`;
  }

  private fetchWit(accept: string): Promise<Response>;
  private fetchWit(
    accept: string,
    output: TransactionInput,
  ): Promise<Response | undefined>;
  private async fetchWit(
    accept: string,
    output?: TransactionInput,
  ): Promise<Response | undefined> {
    const url = output ? this.utxoUrl(output) : this.url;
    const get = this.fetch ?? fetch;
    const res = await get(url, { headers: { accept } });
    if (output && res.status === 404) {
      await res.body?.cancel();
      return undefined;
    }
    if (!res.ok) {
      const text = await readErrorBody(res);
      throw new Error(`failed to get WIT${text ? `: ${text}` : ""}`);
    }
    return res;
  }

  /** Get the WIT of the ledger API. */
  async getWit(): Promise<string> {
    const res = await this.fetchWit(TEXT_PLAIN);
    return res.text();
  }

  /** Get the WIT of the ledger API, encoded as Wasm. */
  async getWitWasm(): Promise<Uint8Array> {
    const res = await this.fetchWit(APPLICATION_WASM);
    return new Uint8Array(await res.arrayBuffer());
  }

  /**
   * Get the WIT of the UTXO created by `output`, describing its methods as
   * `callUtxoMethod` invokes them. Returns `undefined` on a 404, which the
   * ledger responds with if the output does not exist or is spent, or if its
   * contract or instance is missing.
   */
  async getUtxoWit(output: TransactionInput): Promise<string | undefined> {
    const res = await this.fetchWit(TEXT_PLAIN, output);
    return res?.text();
  }

  /** Like `getUtxoWit`, but encoded as Wasm. */
  async getUtxoWitWasm(
    output: TransactionInput,
  ): Promise<Uint8Array | undefined> {
    const res = await this.fetchWit(APPLICATION_WASM, output);
    return res && new Uint8Array(await res.arrayBuffer());
  }

  /**
   * Call the method `name` of the UTXO created by `output` with `args` of
   * `ty.params`, discarding the resulting state, and return its result of
   * `ty.result`.
   */
  async callUtxoMethod(
    output: TransactionInput,
    name: string,
    ty: FuncType,
    args: unknown[],
  ): Promise<unknown> {
    const params = ty.params ?? [];
    if (args.length !== params.length) {
      throw new Error(
        `expected ${params.length} argument(s), got ${args.length}`,
      );
    }
    const [results, finished] = await invoke(
      this.transport(this.utxoUrl(output)),
      LEDGER_UTXO_INSTANCE,
      name,
      params,
      args as InputValue[],
      ty.result ? [ty.result] : [],
    );
    await finished;
    return results[0] as unknown;
  }
}
