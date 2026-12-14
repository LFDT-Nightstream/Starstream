import starstreamLedgerWasm from "file-loader!../starstream_ledger_web.wasm";
import {
  Ledger,
  WasmClient,
  WasmLedger,
  type WasmLedgerOptions,
} from "../../starstream-js/src/index";
import { DEFAULT_CONFIG, type NodeConfig } from "./ledger-config";
import type { HttpRequest, HttpResponse } from "./ledger.worker";

/** State of the in-browser ledger, sent to every tab when it changes. */
export interface LedgerStatus {
  /** Number of ledgers started or stopped so far. */
  generation: number;
  running: boolean;
  config: NodeConfig;
  /** Public key of the admin account, while running. */
  admin?: Uint8Array;
  /** Whether the ledger started from a ledger state. */
  loaded: boolean;
}

export type LedgerHostRequest =
  /**
   * Start a ledger, replacing the running one only if `restart`, and reply
   * with its `LedgerStatus`.
   */
  | {
      type: "start";
      config: NodeConfig;
      options: Omit<WasmLedgerOptions, "admin">;
      restart: boolean;
      port: MessagePort;
    }
  | { type: "stop" }
  /** Fund the account with the public key `account` as the admin. */
  | { type: "fund"; account: Uint8Array; port: MessagePort }
  | { type: "http"; request: HttpRequest; port: MessagePort };

/** Message of a tab on the port it connected to the shared worker with. */
export type LedgerTabMessage =
  /** Serve the in-browser ledger to the tab over `port`. */
  | { type: "connect"; port: MessagePort }
  /** The tab is closing. */
  | { type: "disconnect" };

/** Reply to a request, on its `port`. */
export type Reply<T> = { value: T } | { error: string };

export type LedgerHostResponse =
  | { type: "status"; status: LedgerStatus }
  /** The ledger has a new block. */
  | { type: "changed" };

export function errorMessage(err: unknown): string {
  if (!(err instanceof Error)) {
    return String(err);
  }
  return err.cause === undefined
    ? err.message
    : `${err.message}: ${errorMessage(err.cause)}`;
}

const modules = new Map<string, Promise<WebAssembly.Module>>();

export function loadModule(url: string): Promise<WebAssembly.Module> {
  let module = modules.get(url);
  if (!module) {
    const loading = (async () => {
      const res = await fetch(url);
      if (!res.ok) {
        throw new Error(`failed to fetch \`${url}\`: ${res.status}`);
      }
      return WebAssembly.compile(await res.arrayBuffer());
    })();
    modules.set(url, loading);
    loading.catch(() => {
      if (modules.get(url) === loading) {
        modules.delete(url);
      }
    });
    module = loading;
  }
  return module;
}

/**
 * Answer `request` on `port` with the response of `fetch` to it, aborting it
 * on any message on `port`.
 */
export async function serve(
  fetch: typeof globalThis.fetch,
  { method, url, headers, body }: HttpRequest,
  port: MessagePort,
): Promise<void> {
  const controller = new AbortController();
  port.onmessage = () => controller.abort();
  let response: HttpResponse;
  try {
    const res = await fetch(url, {
      method,
      headers,
      body,
      signal: controller.signal,
    });
    const resHeaders: [string, string][] = [];
    res.headers.forEach((value, name) => resHeaders.push([name, value]));
    response = {
      status: res.status,
      headers: resHeaders,
      body: await res.arrayBuffer(),
    };
  } catch (err) {
    response = {
      status: 502,
      headers: [],
      body: new TextEncoder().encode(errorMessage(err)).buffer as ArrayBuffer,
    };
  }
  port.postMessage(response, [response.body]);
}

/** Amount the admin funds each new wallet with. */
const WALLET_FUNDS = 1_000_000n;

const notRunning: typeof fetch = async () =>
  new Response("the in-browser ledger is not running", { status: 503 });

let node: WasmLedger | undefined;
let ledger: Ledger | undefined;
let status: LedgerStatus = {
  generation: 0,
  running: false,
  config: DEFAULT_CONFIG,
  loaded: false,
};
/** Height of `ledger` last sent to the tabs. */
let height: bigint | undefined;
const ports = new Set<MessagePort>();
let queue = Promise.resolve();

function broadcast(message: LedgerHostResponse): void {
  for (const port of ports) {
    port.postMessage(message);
  }
}

function replace(
  next: WasmLedger | undefined,
  config: NodeConfig,
  admin?: Uint8Array,
  loaded = false,
): void {
  const previous = node;
  node = next;
  ledger = next && new Ledger("http://ledger/", { fetch: next.fetch });
  height = undefined;
  status = {
    generation: status.generation + 1,
    running: next !== undefined,
    config,
    admin,
    loaded,
  };
  broadcast({ type: "status", status });
  previous?.dispose();
}

/**
 * Secret key of the admin, the development admin key `starstream node`
 * defaults to, which only funds new wallets.
 */
const ADMIN_SEED = crypto.subtle
  .digest("SHA-256", new TextEncoder().encode("admin"))
  .then((digest) => new Uint8Array(digest));

/** Client of `node` signing as the admin. */
let faucet: Promise<WasmClient> | undefined;

async function asAdmin<T>(
  f: (client: WasmClient, seed: Uint8Array) => T,
): Promise<Awaited<T>> {
  const current = (faucet ??= (async () =>
    WasmClient.instantiate(
      await loadModule(starstreamLedgerWasm),
      "http://ledger/",
      { fetch: (input, init) => (node?.fetch ?? notRunning)(input, init) },
    ))());
  try {
    return await f(await current, await ADMIN_SEED);
  } catch (err) {
    if (faucet === current) {
      faucet = undefined;
      void current.then(
        (client) => client.dispose(),
        () => {},
      );
    }
    throw err;
  }
}

async function start(
  request: Extract<LedgerHostRequest, { type: "start" }>,
): Promise<LedgerStatus> {
  if (node && !node.failed && !request.restart) {
    return status;
  }
  const admin = await asAdmin((client, seed) => client.publicKey(seed));
  const next = await WasmLedger.start(await loadModule(starstreamLedgerWasm), {
    ...request.options,
    admin,
  });
  replace(next, request.config, admin, request.options.state !== undefined);
  return status;
}

async function fund(account: Uint8Array): Promise<undefined> {
  if (!node) {
    throw new Error("the in-browser ledger is not running");
  }
  await asAdmin((client, seed) => client.fund(seed, account, WALLET_FUNDS));
  check();
  return undefined;
}

/** Run `f` after the requests before, and reply with its result on `port`. */
function enqueue<T>(port: MessagePort, f: () => Promise<T>): void {
  queue = queue.then(async () => {
    let reply: Reply<T>;
    try {
      reply = { value: await f() };
    } catch (err) {
      reply = { error: errorMessage(err) };
    }
    port.postMessage(reply);
  });
}

let checking = false;
let unchecked = false;

/** Tell the tabs if the ledger has a new block. */
function check(): void {
  const current = ledger;
  if (!current) {
    return;
  }
  if (checking) {
    unchecked = true;
    return;
  }
  checking = true;
  unchecked = false;
  void current
    .getBlockHeight()
    .then(
      (h) => {
        if (ledger === current && h !== height) {
          height = h;
          broadcast({ type: "changed" });
        }
      },
      () => {},
    )
    .finally(() => {
      checking = false;
      if (unchecked) {
        check();
      }
    });
}

/** Serve the in-browser ledger to a tab over `port`. */
export function addTab(port: MessagePort): void {
  ports.add(port);
  port.addEventListener("close", () => ports.delete(port));
  port.addEventListener(
    "message",
    ({ data }: MessageEvent<LedgerHostRequest>) => {
      switch (data.type) {
        case "http":
          void serve(node?.fetch ?? notRunning, data.request, data.port).then(
            check,
          );
          return;
        case "start":
          enqueue(data.port, () => start(data));
          return;
        case "fund":
          enqueue(data.port, () => fund(data.account));
          return;
        case "stop":
          queue = queue
            .then(() => replace(undefined, status.config))
            .catch(() => {});
      }
    },
  );
  port.start();
}

self.addEventListener("connect", (event) => {
  const [port] = (event as MessageEvent).ports;
  let tab: MessagePort | undefined;
  port.onmessage = ({ data }: MessageEvent<LedgerTabMessage>) => {
    if (data.type === "connect") {
      tab = data.port;
      addTab(tab);
    } else if (tab) {
      ports.delete(tab);
      tab.close();
      port.close();
    }
  };
});
