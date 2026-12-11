import {
  createHash,
  createPrivateKey,
  createPublicKey,
  sign,
  type KeyObject,
} from "node:crypto";
import { readFile } from "node:fs/promises";
import { join, resolve } from "node:path";
import { afterAll, beforeAll, expect, test, vi } from "vitest";
import * as starstream from "../src/index.ts";

const root = resolve(import.meta.dirname, "../..");
const STARSTREAM_COMPILER_WASM = process.env.STARSTREAM_COMPILER_WASM!;
const STARSTREAM_LEDGER_WASM = process.env.STARSTREAM_LEDGER_WASM!;

function ed25519PrivateKey(seed: Buffer): KeyObject {
  return createPrivateKey({
    key: Buffer.concat([
      Buffer.from("302e020100300506032b657004220420", "hex"),
      seed,
    ]),
    format: "der",
    type: "pkcs8",
  });
}

function ed25519PublicKey(seed: Buffer): Buffer {
  return Buffer.from(
    createPublicKey(ed25519PrivateKey(seed)).export({ format: "jwk" }).x!,
    "base64url",
  );
}

const ADMIN_SEED = createHash("sha256").update("admin").digest();
const ADMIN_PUBLIC_KEY = ed25519PublicKey(ADMIN_SEED);

function cborHead(major: number, n: number): number[] {
  if (n < 24) {
    return [(major << 5) | n];
  }
  if (n < 0x100) {
    return [(major << 5) | 24, n];
  }
  return [(major << 5) | 25, n >> 8, n & 0xff];
}

function cborBytes(bytes: Uint8Array): number[] {
  return [...cborHead(2, bytes.length), ...bytes];
}

/** Admin-signed `COSE_Sign1` envelope funding the admin with nothing, with admin nonce 1. */
function fundEnvelope(network: string): Uint8Array {
  const name = new TextEncoder().encode(network);
  const payload = Uint8Array.from([
    ...cborHead(4, 3),
    ...cborHead(3, name.length),
    ...name,
    0,
    ...cborHead(4, 3),
    1,
    ...cborBytes(ADMIN_PUBLIC_KEY),
    0,
  ]);
  const header = Uint8Array.from([
    0xa2,
    0x01,
    0x27,
    0x04,
    ...cborBytes(ADMIN_PUBLIC_KEY),
  ]);
  const signature = sign(
    null,
    Uint8Array.from([
      ...cborHead(4, 4),
      ...cborHead(3, 10),
      ...Buffer.from("Signature1"),
      ...cborBytes(header),
      ...cborBytes(new Uint8Array()),
      ...cborBytes(payload),
    ]),
    ed25519PrivateKey(ADMIN_SEED),
  );
  return Uint8Array.from([
    0xd2,
    ...cborHead(4, 4),
    ...cborBytes(header),
    0xa0,
    ...cborBytes(payload),
    ...cborBytes(signature),
  ]);
}

function leb128(n: number): number[] {
  const out: number[] = [];
  do {
    out.push((n > 0x7f ? 0x80 : 0) | (n & 0x7f));
    n >>>= 7;
  } while (n > 0);
  return out;
}

/** Ledger state file, as written by `starstream ledger state pack`. */
function stateFile(blocks: Uint8Array[][]): Uint8Array {
  return Uint8Array.from([
    ...leb128(blocks.length),
    ...blocks.flatMap((envelopes) => [
      ...leb128(envelopes.length),
      ...envelopes.flatMap((envelope) => [
        ...leb128(envelope.length),
        ...envelope,
      ]),
    ]),
  ]);
}

const WASM_MAGIC = Uint8Array.of(0x00, 0x61, 0x73, 0x6d);

let compiler: starstream.WasmCompiler;
let module: WebAssembly.Module;
let node: starstream.WasmLedger;
let ledger: starstream.Ledger;
let wasm: Uint8Array;
let contract: Uint8Array;

beforeAll(async () => {
  compiler = await starstream.WasmCompiler.instantiate(
    await WebAssembly.compile(await readFile(STARSTREAM_COMPILER_WASM)),
  );
  const source = await readFile(join(root, "examples/score.star"), "utf8");
  const extras = await readFile(
    join(import.meta.dirname, "score-extras.star"),
    "utf8",
  );
  ({ component: wasm } = compiler.compile("score.star", {
    "score.star": `${source}\n${extras}`,
  }));
  contract = await starstream.digest(wasm);

  module = await WebAssembly.compile(await readFile(STARSTREAM_LEDGER_WASM));
  node = await starstream.WasmLedger.start(module, {
    network: "dev",
    admin: ADMIN_PUBLIC_KEY,
    state: stateFile([[fundEnvelope("dev")]]),
  });
  ledger = new starstream.Ledger("http://ledger", { fetch: node.fetch });
}, 600_000);

afterAll(() => {
  node?.dispose();
});

test("initial block", async () => {
  expect(await ledger.getNetworkName()).toBe("dev");
  expect(await ledger.getBlockHeight()).toBe(1n);
  expect(await ledger.getBlock(0n)).toEqual([fundEnvelope("dev")]);
  expect(await ledger.getBlock(1n)).toBeUndefined();
  expect(await ledger.getAdminNonce()).toBe(1n);
  expect(await ledger.exportState()).toEqual(
    stateFile([[fundEnvelope("dev")]]),
  );

  expect(await ledger.getWit()).toContain("get-name: func() -> string;");
  const witWasm = await ledger.getWitWasm();
  expect(witWasm.subarray(0, 4)).toEqual(WASM_MAGIC);
});

test("concurrent requests", async () => {
  const controller = new AbortController();
  const stalled = node.fetch("http://ledger/rpc", {
    method: "POST",
    headers: { "content-type": "application/vnd.bytecodealliance.wrpc" },
    body: new ReadableStream(),
    duplex: "half",
    signal: controller.signal,
  } as RequestInit);
  expect(await ledger.getNetworkName()).toBe("dev");
  controller.abort();
  await expect(stalled).rejects.toMatchObject({ name: "AbortError" });
});

test("request body", async () => {
  let request: Request | undefined;
  const client = new starstream.Ledger("http://ledger", {
    fetch: async (input, init) => {
      request = new Request(input, init);
      return node.fetch(request.clone());
    },
  });
  expect(await client.getNetworkName()).toBe("dev");
  const body = new Uint8Array(await request!.arrayBuffer());
  const post = (chunks: unknown[], length?: number, error?: Error) =>
    node.fetch("http://ledger/rpc", {
      method: "POST",
      headers: {
        "content-type": "application/vnd.bytecodealliance.wrpc",
        ...(length === undefined ? {} : { "content-length": String(length) }),
      },
      body: new ReadableStream({
        start(controller) {
          for (const chunk of chunks) {
            controller.enqueue(chunk);
          }
          if (error) {
            controller.error(error);
          } else {
            controller.close();
          }
        },
      }),
      duplex: "half",
    } as RequestInit);

  const exact = await post([body], body.length);
  expect(exact.status).toBe(200);
  const excess = await post([body, Uint8Array.of(0)], body.length);
  expect(excess.status).toBe(400);
  const large = await node.fetch("http://ledger/rpc", {
    method: "POST",
    headers: { "content-type": "application/cose" },
    body: new Uint8Array((1 << 24) + 1),
  });
  expect(large.status).toBe(413);
  await expect(post(["text"])).rejects.toThrow(TypeError);
  await expect(post([], undefined, new Error("body failed"))).rejects.toThrow(
    "body failed",
  );
});

test("options", async () => {
  const node = await starstream.WasmLedger.start(module, {
    network: "options",
    admin: ADMIN_PUBLIC_KEY,
    maxRequests: 1,
    fuel: 1n,
    cardanoBlockHeight: 1n,
    cardanoCurrentSlot: -1n,
  });
  const ledger = new starstream.Ledger("http://ledger", { fetch: node.fetch });
  expect(await ledger.getNetworkName()).toBe("options");
  expect(await ledger.getBlockHeight()).toBe(0n);
  expect(await ledger.getBlock(0n)).toBeUndefined();
  expect(node.failed).toBe(false);
  node.dispose();
  expect(node.failed).toBe(true);
  await expect(ledger.getNetworkName()).rejects.toThrow("ledger disposed");
});

test("start failure", async () => {
  await expect(
    starstream.WasmLedger.start(module, {
      network: "dev",
      admin: ADMIN_PUBLIC_KEY,
      state: stateFile([[fundEnvelope("dev"), fundEnvelope("dev")]]),
    }),
  ).rejects.toThrow("failed to admit envelope 1 of block 0");
  await expect(
    starstream.WasmLedger.start(module, {
      network: "dev",
      admin: ADMIN_PUBLIC_KEY,
      state: Uint8Array.of(1),
    }),
  ).rejects.toThrow("failed to decode the ledger state");
});

test("compile failure", () => {
  expect(() =>
    compiler.compile("broken.star", { "broken.star": "script fn" }),
  ).toThrow("broken.star");
});

test("base URL", () => {
  expect(() => new starstream.Ledger("http://localhost/?token=abc")).toThrow(
    "must not contain a query or fragment",
  );
  expect(() => new starstream.Ledger("http://localhost/#rpc")).toThrow(
    "must not contain a query or fragment",
  );
});

test("cancel the body of a missing UTXO WIT", async () => {
  const cancel = vi.fn();
  const client = new starstream.Ledger("http://localhost", {
    fetch: async () =>
      new Response(new ReadableStream({ cancel }), { status: 404 }),
  });
  expect(
    await client.getUtxoWit({ transaction: new Uint8Array(32), index: 0 }),
  ).toBeUndefined();
  expect(cancel).toHaveBeenCalledOnce();
});

test("cancel an oversized error body", async () => {
  const cancel = vi.fn();
  const client = new starstream.Ledger("http://localhost", {
    fetch: async () =>
      new Response(
        new ReadableStream({
          pull(controller) {
            controller.enqueue(new Uint8Array(1 << 16));
          },
          cancel,
        }),
        { status: 500 },
      ),
  });
  await expect(client.getNetworkName()).rejects.toThrow(
    /^HTTP request failed with status 500$/,
  );
  expect(cancel).toHaveBeenCalledOnce();
});

test("missing", async () => {
  const missing = await starstream.digest(new Uint8Array());
  expect(await ledger.getContractWasm(missing)).toBeUndefined();
  expect(await ledger.getContractEnvelope(missing)).toBeUndefined();
  expect(await ledger.getTransaction(missing)).toBeUndefined();
  expect(await ledger.getTransactionEnvelope(missing)).toBeUndefined();
  expect(
    await ledger.getOutput({ transaction: missing, index: 0 }),
  ).toBeUndefined();
  expect(
    await ledger.getUtxoWit({ transaction: missing, index: 0 }),
  ).toBeUndefined();
  expect(
    await ledger.getUtxoWitWasm({ transaction: missing, index: 0 }),
  ).toBeUndefined();
  await expect(ledger.getTransaction(missing.subarray(1))).rejects.toThrow(
    "fixed-length list",
  );

  const key = ed25519PublicKey(createHash("sha256").update("missing").digest());
  expect(await ledger.getAccountBalance(key)).toBeUndefined();
  expect(await ledger.getAccountNonce(key)).toBeUndefined();
  await expect(ledger.getAccountNonce(key.subarray(1))).rejects.toThrow(
    "fixed-length list",
  );
});

test("unpublished contract script call", async () => {
  const height = await ledger.getBlockHeight();
  const client = await starstream.WasmClient.instantiate(
    module,
    "http://ledger",
    { fetch: node.fetch },
  );
  await expect(
    client.callCoordinationScript(contract, "example", []),
  ).rejects.toThrow("failed to get coordination script type");
  const call = await client.callCoordinationScript(contract, "example", [], {
    imports: [wasm],
    signer: ADMIN_PUBLIC_KEY,
  });
  const transaction = await client.submitTransaction(
    ADMIN_SEED,
    call.transaction,
  );
  const tx = await ledger.getTransaction(transaction);
  expect(tx?.outputs.map((output) => output.contract)).toEqual([contract]);
  expect(await ledger.getBlockHeight()).toBe(height + 1n);
  expect(await ledger.getContractWasm(contract)).toBeUndefined();
  client.dispose();
}, 600_000);

test("contract and UTXO method calls", async () => {
  const height = await ledger.getBlockHeight();
  const adminNonce = await ledger.getAdminNonce();
  const balance = (await ledger.getAccountBalance(ADMIN_PUBLIC_KEY)) ?? 0n;
  const nonce = (await ledger.getAccountNonce(ADMIN_PUBLIC_KEY)) ?? 0n;
  let disposeOnFetch = false;
  const client = await starstream.WasmClient.instantiate(
    module,
    "http://ledger",
    {
      fetch: (input, init) => {
        if (disposeOnFetch) {
          client.dispose();
        }
        return node.fetch(input, init);
      },
      fuel: 10_000_000n,
    },
  );
  await client.fund(ADMIN_SEED, ADMIN_PUBLIC_KEY, 1000000000n);
  expect(await ledger.getAdminNonce()).toBe(adminNonce + 1n);
  expect(await ledger.getAccountBalance(ADMIN_PUBLIC_KEY)).toBe(
    balance + 1000000000n,
  );
  expect(await ledger.getAccountNonce(ADMIN_PUBLIC_KEY)).toBe(nonce);
  expect(await client.publishContract(ADMIN_SEED, wasm)).toEqual(contract);
  await expect(client.publishContract(ADMIN_SEED, wasm)).rejects.toThrow(
    "failed to publish contract",
  );
  expect(await ledger.getAccountNonce(ADMIN_PUBLIC_KEY)).toBe(nonce + 1n);
  expect(await ledger.getBlockHeight()).toBe(height + 2n);
  expect(await ledger.getBlock(height)).toHaveLength(1);
  expect(await ledger.getBlock(height + 2n)).toBeUndefined();

  expect(await ledger.getContractWasm(contract)).toEqual(wasm);
  const warn = vi.spyOn(console, "warn").mockImplementation(() => {});
  vi.stubGlobal("crypto", {});
  try {
    expect(await ledger.getContractWasm(contract)).toEqual(wasm);
    expect(warn).toHaveBeenCalledExactlyOnceWith(
      `\`crypto.subtle\` is unavailable, skipping validation of contract \`${starstream.encodeDigest(contract)}\``,
    );
  } finally {
    vi.unstubAllGlobals();
    warn.mockRestore();
  }
  const envelope = await ledger.getContractEnvelope(contract);
  expect(envelope).toBeInstanceOf(Uint8Array);
  expect(await ledger.getBlock(height + 1n)).toEqual([envelope]);

  const exampleCall = await client.callCoordinationScript(
    contract,
    "example",
    [],
    { signer: ADMIN_PUBLIC_KEY },
  );
  expect(exampleCall.result).toBeUndefined();
  const exampleTransaction = await client.submitTransaction(
    ADMIN_SEED,
    exampleCall.transaction,
  );
  const example = { transaction: exampleTransaction, index: 0 };
  const exampleTx = await ledger.getTransaction(exampleTransaction);
  expect(exampleTx?.inputs).toEqual([]);
  expect(exampleTx?.outputs).toHaveLength(1);
  const [output] = exampleTx!.outputs;
  expect(output.contract).toEqual(contract);
  expect(output.instance).toBe("score-progress");
  expect(output.methods).toHaveLength(6);
  expect(output.state).not.toHaveLength(0);
  expect(await ledger.getOutput(example)).toEqual(output);
  expect(
    await ledger.getOutput({ transaction: exampleTransaction, index: 1 }),
  ).toBeUndefined();
  expect(await ledger.getBlockHeight()).toBe(height + 3n);

  expect(await ledger.getUtxoWit(example)).toContain(
    "get-chips: func() -> u64;",
  );
  const utxoWitWasm = await ledger.getUtxoWitWasm(example);
  expect(utxoWitWasm?.subarray(0, 4)).toEqual(WASM_MAGIC);
  expect(
    await ledger.callUtxoMethod(
      example,
      "get-chips",
      { result: starstream.t.u64 },
      [],
    ),
  ).toBe(42n);
  expect(
    await ledger.callUtxoMethod(
      example,
      "get-mult",
      { result: starstream.t.u64 },
      [],
    ),
  ).toBe(4n);
  expect(
    await ledger.callUtxoMethod(
      example,
      "plus-chips",
      { params: [starstream.t.u64] },
      [1n],
    ),
  ).toBeUndefined();
  expect(
    await ledger.callUtxoMethod(
      example,
      "get-chips",
      { result: starstream.t.u64 },
      [],
    ),
  ).toBe(42n);
  const methods = ["get-chips", "get-mult"];
  expect(
    await Promise.all(
      Array.from({ length: 32 }, (_, i) =>
        ledger.callUtxoMethod(
          example,
          methods[i % 2],
          { result: starstream.t.u64 },
          [],
        ),
      ),
    ),
  ).toEqual(Array.from({ length: 32 }, (_, i) => (i % 2 ? 4n : 42n)));
  await expect(
    ledger.callUtxoMethod(
      example,
      "plus-chips",
      { params: [starstream.t.u64] },
      [],
    ),
  ).rejects.toThrow("expected 1 argument(s), got 0");
  await expect(
    ledger.callUtxoMethod(example, "missing", {}, []),
  ).rejects.toThrow("status 404");

  expect(await client.getCoordinationScriptType(contract, "update")).toEqual({
    params: [starstream.TransactionInput],
    result: undefined,
  });
  expect(
    await client.getCoordinationScriptType(contract, "total-value"),
  ).toEqual({
    params: [
      starstream.t.record([
        { name: "amount", ty: starstream.t.s64 },
        { name: "price", ty: starstream.t.s64 },
      ]),
    ],
    result: starstream.t.s64,
  });
  expect(await client.getCoordinationScripts(contract)).toContainEqual({
    name: "update",
    params: [{ name: expect.any(String), ty: starstream.TransactionInput }],
    result: undefined,
  });
  expect(await client.getCoordinationScripts(contract)).toContainEqual({
    name: "attach",
    params: [],
    unsupported: "parameter `t`: tokens are not supported",
  });
  expect(await client.getCoordinationScripts(contract)).toContainEqual({
    name: "attach-chip",
    params: [],
    unsupported: "parameter `c`: tokens are not supported",
  });
  expect(
    (await client.getCoordinationScripts(contract)).map(({ name }) => name),
  ).not.toContainEqual(expect.stringMatching(/^test/));
  expect(await client.getContractCoordinationScripts(wasm)).toEqual(
    await client.getCoordinationScripts(contract),
  );
  expect(await client.getContractCoordinationScripts(wasm, [wasm])).toEqual(
    await client.getCoordinationScripts(contract),
  );
  const utxoMethods = await client.getUtxoMethods(contract, "score-progress");
  expect(utxoMethods).toContainEqual({
    name: "get-chips",
    params: [],
    result: starstream.t.u64,
  });
  expect(utxoMethods).toContainEqual({
    name: "plus-chips",
    params: [{ name: expect.any(String), ty: starstream.t.u64 }],
    result: undefined,
  });
  expect(
    await client.callCoordinationScript(contract, "total-value", [
      { amount: 2n, price: 3n },
    ]),
  ).toMatchObject({ result: 6n });
  expect(
    (await client.getCoordinationScriptType(contract, "new-progress")).result,
  ).toBe(starstream.UtxoOutput);
  expect(
    await client.callCoordinationScript(contract, "new-progress", []),
  ).toMatchObject({ result: 0 });
  await expect(
    client.callCoordinationScript(contract, "spin", []),
  ).rejects.toThrow("all fuel consumed");
  const call = await client.callCoordinationScript(
    contract,
    "update",
    [example],
    { signer: ADMIN_PUBLIC_KEY },
  );
  expect(call.result).toBeUndefined();
  const transaction = await client.submitTransaction(
    ADMIN_SEED,
    call.transaction,
  );
  await expect(
    client.submitTransaction(ADMIN_SEED, call.transaction),
  ).rejects.toThrow("failed to submit transaction");
  const tx = await ledger.getTransaction(transaction);
  expect(tx?.inputs).toEqual([example]);
  expect(tx?.nonces).toEqual([[new Uint8Array(ADMIN_PUBLIC_KEY), nonce + 3n]]);
  expect(tx?.outputs).toHaveLength(1);
  expect(tx?.outputs[0].contract).toEqual(contract);
  expect(tx?.outputs[0].instance).toBe("score-progress");
  const txEnvelope = await ledger.getTransactionEnvelope(transaction);
  expect(txEnvelope).toBeInstanceOf(Uint8Array);
  expect(await ledger.getBlockHeight()).toBe(height + 4n);
  expect(await ledger.getBlock(height + 3n)).toEqual([txEnvelope]);
  expect(await ledger.getOutput({ transaction, index: 0 })).toEqual(
    tx?.outputs[0],
  );
  expect(await ledger.getCoroutineTip(output.coroutine)).toEqual({
    transaction,
    index: 0,
  });
  expect(await ledger.getUtxoWit({ transaction, index: 0 })).toContain(
    "get-chips: func() -> u64;",
  );
  expect(
    await ledger.callUtxoMethod(
      { transaction, index: 0 },
      "get-chips",
      { result: starstream.t.u64 },
      [],
    ),
  ).toBe(47n);
  const spend = await client.callCoordinationScript(
    contract,
    "update",
    [{ transaction, index: 0 }],
    { signer: ADMIN_PUBLIC_KEY },
  );
  const spent = await client.submitTransaction(ADMIN_SEED, spend.transaction);
  expect(
    await ledger.callUtxoMethod(
      { transaction: spent, index: 0 },
      "get-chips",
      { result: starstream.t.u64 },
      [],
    ),
  ).toBe(52n);
  disposeOnFetch = true;
  await client.fund(ADMIN_SEED, ADMIN_PUBLIC_KEY, 1n);
  await expect(client.publishContract(ADMIN_SEED, wasm)).rejects.toThrow(
    "client disposed",
  );
}, 600_000);

test("token coroutines", async () => {
  const source = await readFile(
    join(root, "starstream-to-wasm/tests/inputs/token_attach.star"),
    "utf8",
  );
  const { component } = compiler.compile("token.star", {
    "token.star": `${source}\nscript fn create() {\n    let t = MyToken::my_mint();\n    t.attach(Holder::new());\n}\n`,
  });
  const tokenNode = await starstream.WasmLedger.start(module, {
    network: "dev",
    admin: ADMIN_PUBLIC_KEY,
    state: stateFile([[fundEnvelope("dev")]]),
  });
  try {
    const tokenLedger = new starstream.Ledger("http://ledger", {
      fetch: tokenNode.fetch,
    });
    const client = await starstream.WasmClient.instantiate(
      module,
      "http://ledger",
      { fetch: tokenNode.fetch, fuel: 10_000_000n },
    );
    try {
      await client.fund(ADMIN_SEED, ADMIN_PUBLIC_KEY, 1000000000n);
      const tokenContract = await client.publishContract(ADMIN_SEED, component);
      const transactions = [];
      for (let i = 0; i < 2; i++) {
        const call = await client.callCoordinationScript(
          tokenContract,
          "create",
          [],
          { signer: ADMIN_PUBLIC_KEY },
        );
        transactions.push(
          await client.submitTransaction(ADMIN_SEED, call.transaction),
        );
      }
      const [first, second] = transactions;
      const firstTx = await tokenLedger.getTransaction(first);
      const tx = await tokenLedger.getTransaction(second);
      expect(
        tx?.outputs.map(({ tokens }) => tokens.map(({ origin }) => origin)),
      ).toEqual([[{ kind: "minted", value: 0 }]]);
      expect(
        await tokenLedger.getTokenCoroutine({ transaction: first, index: 0 }),
      ).toEqual(firstTx!.outputs[0].coroutine);
      expect(
        await tokenLedger.getTokenCoroutine({ transaction: second, index: 0 }),
      ).toEqual(tx!.outputs[0].coroutine);
      expect(
        await tokenLedger.getTokenCoroutine({ transaction: first, index: 1 }),
      ).toBeUndefined();
    } finally {
      client.dispose();
    }
  } finally {
    tokenNode.dispose();
  }
}, 600_000);
