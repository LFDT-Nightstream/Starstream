import { decode, encode, Tag } from "cbor2";
import {
  digest,
  encodeDigest,
  type Ledger,
  parseDigest,
  type Transaction,
  type TransactionOutput,
} from "../../starstream-js/src/index";

const FUND_CONTEXT = 0;
const PUBLISH_CONTEXT = 1;
const TRANSACTION_CONTEXT = 2;
const COSE_SIGN = 98;
const COSE_SIGN1 = 18;
const KID = 4;

interface EnvelopeCommon {
  digest: string;
  /** Hex-encoded public keys of the signers. */
  signers: string[];
  /** Size of the envelope in bytes. */
  size: number;
}

/** Envelope of a block, decoded. */
export type EnvelopeInfo = EnvelopeCommon &
  (
    | { kind: "fund"; account: string; amount: bigint; nonce: bigint }
    | { kind: "publish"; nonce: bigint; wasmSize: number }
    | { kind: "transaction" }
  );

export interface BlockInfo {
  height: bigint;
  envelopes: EnvelopeInfo[];
}

export interface UtxoInfo {
  /** Digest of the transaction that created it, empty for genesis outputs. */
  transaction: string;
  index: number;
  contract: string;
  instance: string;
  /** Size of its storage in bytes. */
  storage: number;
  /** Height of the block that created it, 0 for genesis outputs. */
  height: bigint;
  /** Digest of the transaction that spent it, if any. */
  spentBy?: string;
}

/** Reference to an output. */
export interface UtxoRef {
  /** Digest of the transaction that created it, empty for genesis outputs. */
  transaction: string;
  index: number;
}

export interface TransactionInfo {
  digest: string;
  height: bigint;
  signers: string[];
  inputs: UtxoRef[];
  outputs: number;
  events: { abiName: string; name: string; params: number }[];
  /** Size of the proof in bytes, 0 without one. */
  proof: number;
}

export interface ContractInfo {
  digest: string;
  /** Height of the block that published it, absent if not published. */
  height?: bigint;
  publisher?: string;
  /** Size of the component in bytes, if published on the ledger. */
  size?: number;
}

export interface AccountInfo {
  /** Hex-encoded Ed25519 public key. */
  key: string;
  balance?: bigint;
  nonce?: bigint;
  /** Sum of the amounts the account was funded with. */
  funded: bigint;
}

/** Everything the ledger exposes, indexed for display. */
export interface ExplorerState {
  network: string;
  height: bigint;
  adminNonce: bigint;
  /** Blocks in ascending order of height. */
  blocks: BlockInfo[];
  contracts: ContractInfo[];
  transactions: TransactionInfo[];
  /** Genesis outputs first, then transaction outputs in block order. */
  utxos: UtxoInfo[];
  accounts: AccountInfo[];
}

function hex(bytes: Uint8Array): string {
  return Array.from(bytes, (b) => b.toString(16).padStart(2, "0")).join("");
}

function bytes(v: unknown, what: string): Uint8Array {
  if (!(v instanceof Uint8Array)) {
    throw new Error(`${what} is not a byte string`);
  }
  return v;
}

function int(v: unknown, what: string): bigint {
  if (typeof v !== "number" && typeof v !== "bigint") {
    throw new Error(`${what} is not an integer`);
  }
  return BigInt(v);
}

function signer(header: unknown): string {
  const map = decode(bytes(header, "protected header"), { preferMap: true });
  if (!(map instanceof Map)) {
    throw new Error("protected header is not a map");
  }
  return hex(bytes(map.get(KID), "`kid` header"));
}

/** Decode `envelope`, a `COSE_Sign` or `COSE_Sign1`, without verifying it. */
export async function readEnvelope(
  envelope: Uint8Array,
): Promise<EnvelopeInfo> {
  const cose = decode(envelope, { preferMap: true });
  if (
    !(cose instanceof Tag) ||
    (cose.tag !== COSE_SIGN && cose.tag !== COSE_SIGN1) ||
    !Array.isArray(cose.contents)
  ) {
    throw new Error("envelope is not a `COSE_Sign` or `COSE_Sign1`");
  }
  const [header, , payloadValue, signatures] = cose.contents as unknown[];
  const signers =
    cose.tag === COSE_SIGN1
      ? [signer(header)]
      : (signatures as unknown[][]).map(([header]) => signer(header));
  const payload = bytes(payloadValue, "payload");
  const decoded = decode(payload, { preferMap: true });
  if (!Array.isArray(decoded) || decoded.length !== 3) {
    throw new Error("payload is not a `[network, context, message]` array");
  }
  const [network, context, message] = decoded as [string, number, unknown];
  const messageBytes = payload.subarray(1 + encode(network).length + 1);
  const common = { signers, size: envelope.length };
  switch (context) {
    case FUND_CONTEXT: {
      const [nonce, account, amount] = message as unknown[];
      return {
        ...common,
        kind: "fund",
        digest: encodeDigest(await digest(messageBytes)),
        account: hex(bytes(account, "account")),
        amount: int(amount, "amount"),
        nonce: int(nonce, "nonce"),
      };
    }
    case PUBLISH_CONTEXT: {
      const [nonce, wasm] = message as unknown[];
      const component = bytes(wasm, "contract");
      return {
        ...common,
        kind: "publish",
        digest: encodeDigest(await digest(component)),
        nonce: int(nonce, "nonce"),
        wasmSize: component.length,
      };
    }
    case TRANSACTION_CONTEXT:
      return {
        ...common,
        kind: "transaction",
        digest: encodeDigest(await digest(messageBytes)),
      };
  }
  throw new Error(`unknown envelope context \`${context}\``);
}

/**
 * Index of a ledger, which decodes each block and fetches each transaction
 * once, as neither change until the ledger is replaced by another one.
 */
export class Explorer {
  private readonly blocks = new Map<bigint, BlockInfo>();
  private readonly transactions = new Map<string, Transaction>();
  private genesis: TransactionOutput[] | undefined;

  constructor(
    private readonly ledger: Ledger,
    private readonly network: string,
    /** Public key of the admin, if known. */
    private readonly admin: string | undefined,
  ) {}

  private async fetchBlock(height: bigint): Promise<BlockInfo> {
    const envelopes = (await this.ledger.getBlock(height)) ?? [];
    return {
      height,
      envelopes: await Promise.all(envelopes.map(readEnvelope)),
    };
  }

  private async block(height: bigint): Promise<BlockInfo> {
    let block = this.blocks.get(height);
    if (!block) {
      block = await this.fetchBlock(height);
      this.blocks.set(height, block);
    }
    return block;
  }

  /**
   * Forget the ledger if its last known block changed, which means that
   * another ledger replaced it at the same URL.
   */
  private async validate(): Promise<void> {
    const known = this.blocks.get(BigInt(this.blocks.size));
    if (!known) {
      this.genesis = undefined;
      return;
    }
    const digests = ({ envelopes }: BlockInfo) =>
      envelopes.map(({ digest }) => digest).join();
    const block = await this.fetchBlock(known.height);
    if (digests(block) !== digests(known)) {
      this.blocks.clear();
      this.transactions.clear();
      this.genesis = undefined;
    }
  }

  private async transaction(digest: string): Promise<Transaction> {
    let tx = this.transactions.get(digest);
    if (!tx) {
      tx = await this.ledger.getTransaction(parseDigest(digest));
      if (!tx) {
        throw new Error(`transaction \`${digest}\` not found`);
      }
      this.transactions.set(digest, tx);
    }
    return tx;
  }

  async state(): Promise<ExplorerState> {
    const { ledger } = this;
    await this.validate();
    const [height, adminNonce] = await Promise.all([
      ledger.getBlockHeight(),
      ledger.getAdminNonce(),
    ]);
    this.genesis ??= await ledger.getGenesisOutputs();
    const blocks: BlockInfo[] = [];
    for (let h = 1n; h <= height; h++) {
      blocks.push(await this.block(h));
    }

    const contracts = new Map<string, ContractInfo>();
    const transactions: TransactionInfo[] = [];
    const utxos = new Map<string, UtxoInfo>();
    const funded = new Map<string, bigint>();
    const addOutputs = (
      transaction: string,
      outputs: TransactionOutput[],
      height: bigint,
    ) =>
      outputs.forEach(({ contract: bytes, instance, storage }, index) => {
        const contract = encodeDigest(bytes);
        if (!contracts.has(contract)) {
          contracts.set(contract, { digest: contract });
        }
        utxos.set(`${transaction}:${index}`, {
          transaction,
          index,
          contract,
          instance,
          storage: storage.length,
          height,
        });
      });

    const admins = new Set(
      blocks.flatMap(({ envelopes }) =>
        envelopes.flatMap(({ kind, signers }) =>
          kind === "fund" ? signers : [],
        ),
      ),
    );
    if (this.admin) {
      admins.add(this.admin);
    }
    addOutputs("", this.genesis, 0n);
    for (const { height, envelopes } of blocks) {
      for (const envelope of envelopes) {
        for (const key of envelope.signers) {
          if (
            (envelope.kind === "transaction" || !admins.has(key)) &&
            !funded.has(key)
          ) {
            funded.set(key, 0n);
          }
        }
        switch (envelope.kind) {
          case "fund":
            funded.set(
              envelope.account,
              (funded.get(envelope.account) ?? 0n) + envelope.amount,
            );
            break;
          case "publish":
            contracts.set(envelope.digest, {
              digest: envelope.digest,
              height,
              publisher: envelope.signers[0],
              size: envelope.wasmSize,
            });
            break;
          case "transaction": {
            const tx = await this.transaction(envelope.digest);
            const inputs = tx.inputs.map(({ transaction, index }): UtxoRef => ({
              transaction: transaction ? encodeDigest(transaction) : "",
              index,
            }));
            for (const { transaction, index } of inputs) {
              const utxo = utxos.get(`${transaction}:${index}`);
              if (utxo) {
                utxo.spentBy = envelope.digest;
              }
            }
            addOutputs(envelope.digest, tx.outputs, height);
            transactions.push({
              digest: envelope.digest,
              height,
              signers: envelope.signers,
              inputs,
              outputs: tx.outputs.length,
              events: tx.events.map(({ abiName, name, params }) => ({
                abiName,
                name,
                params: params.length,
              })),
              proof: tx.proof.length,
            });
          }
        }
      }
    }

    const accounts = await Promise.all(
      Array.from(funded, async ([key, funded]): Promise<AccountInfo> => {
        const account = Uint8Array.from(key.match(/../g)!, (b) =>
          parseInt(b, 16),
        );
        const [balance, nonce] = await Promise.all([
          ledger.getAccountBalance(account),
          ledger.getAccountNonce(account),
        ]);
        return { key, balance, nonce, funded };
      }),
    );
    return {
      network: this.network,
      height,
      adminNonce,
      blocks,
      contracts: [...contracts.values()],
      transactions,
      utxos: [...utxos.values()],
      accounts,
    };
  }
}
