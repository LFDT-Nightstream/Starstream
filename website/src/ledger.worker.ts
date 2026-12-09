import starstreamWasm from "file-loader!../starstream.wasm";
import starstreamLedgerWasm from "file-loader!../starstream_ledger_web.wasm";
import starstreamCompilerWasm from "file-loader!../starstream_compiler_web.wasm";
import { Directory, File, type Inode } from "@bjorn3/browser_wasi_shim";
import {
  digest,
  encodeDigest,
  type FuncType,
  Ledger,
  parseDigest,
  type Signature,
  TransactionInput,
  type Type,
  UtxoOutput,
  WasmClient,
  WasmCompiler,
} from "../../starstream-js/src/index";
import { runStarstream } from "./starstream";
import { DEFAULT_CONFIG, type NodeConfig } from "./ledger-config";
import { Explorer, type ExplorerState } from "./ledger-explorer";
import {
  addTab,
  errorMessage,
  type LedgerHostRequest,
  type LedgerHostResponse,
  type LedgerStatus,
  loadModule,
  type Reply,
  serve,
} from "./ledger.shared";

/** Status of the ledger the page is connected to. */
export interface NodeInfo {
  running: boolean;
  /**
   * URL of the ledger, through the service worker for the in-browser one.
   */
  url: string;
  /** Whether the ledger is a remote one rather than the in-browser one. */
  remote: boolean;
  /** Whether the in-browser ledger is shared with the other tabs. */
  shared: boolean;
  config: NodeConfig;
  network?: string;
  adminPublicKey?: string;
  error?: string;
}

/** Contract published from the page. */
export interface Published {
  /** Path of the component. */
  path: string;
}

/** Coordination script or UTXO method. */
export interface Func {
  name: string;
  /** Parameters, UTXO ones of type `TransactionInput`. */
  params: { name: string; ty: Type; utxo: boolean }[];
  result?: Type;
  /** Whether the result is a UTXO, of type `UtxoOutput`. */
  resultUtxo: boolean;
  /** Why the page cannot call it, if it cannot. */
  unsupported?: string;
}

/** Action of the page. */
export type LedgerCall =
  | { op: "publish"; files: { name: string; data: Uint8Array }[] }
  | { op: "publishFile"; path: string }
  | { op: "newWallet" }
  | { op: "importWallet"; key: Uint8Array }
  | { op: "useWallet"; key: string }
  | { op: "exportWallet"; key: string }
  | {
      op: "script";
      contract: string;
      script: string;
      args: unknown[];
    }
  | { op: "scripts"; contract: string }
  | { op: "utxoMethods"; contract: string; instance: string }
  | {
      op: "utxo";
      utxo: TransactionInput;
      method: string;
      ty: FuncType;
      args: unknown[];
    }
  | { op: "download"; contract: string }
  | { op: "exportState" };

/** Request forwarded from the service worker. */
export interface HttpRequest {
  method: string;
  url: string;
  headers: [string, string][];
  body: ArrayBuffer | undefined;
}

/** Response to a `HttpRequest`. */
export interface HttpResponse {
  status: number;
  headers: [string, string][];
  body: ArrayBuffer;
}

export type LedgerWorkerRequest =
  /**
   * Serve the in-browser ledger under `path` of the service worker, reaching
   * it over `host`, a port of the shared worker, or in this worker without one.
   */
  | { type: "init"; path: string; host?: MessagePort }
  /** The shared worker failed to load: run the in-browser ledger here. */
  | { type: "hostError" }
  /** Run `line` in the terminal, answered by a `done` with its `command`. */
  | { type: "exec"; line: string; command: number }
  | {
      type: "upload";
      files: { path: string; data: Uint8Array }[];
      command: number;
    }
  | { type: "cancel" }
  /** Start the in-browser ledger, from the ledger state `state` if given. */
  | { type: "start"; config: NodeConfig; state?: Uint8Array }
  | { type: "connect"; url: string }
  | { type: "stop" }
  | { type: "explore" }
  /** Send the node, files and explorer of the tab again, to a page reattaching to it. */
  | { type: "sync" }
  | { type: "download"; path: string }
  | { type: "call"; id: number; call: LedgerCall }
  | { type: "http"; request: HttpRequest; port: MessagePort };

export type LedgerWorkerResponse =
  | { type: "stdout" | "stderr"; text: string }
  | { type: "done"; command: number }
  | { type: "download"; path: string; data: Uint8Array }
  | { type: "node"; info: NodeInfo }
  | {
      type: "explorer";
      state: ExplorerState | undefined;
      /** Hex-encoded public keys of the wallets of the tab. */
      wallets: string[];
      /** Hex-encoded public key of the active wallet, if any. */
      wallet: string | undefined;
      /** Contracts published from the page, by digest. */
      published: Record<string, Published>;
      error?: string;
    }
  | {
      type: "files";
      paths: string[];
    }
  | { type: "reply"; id: number; result?: unknown; error?: string };

/** URL of the in-browser ledger, through the service worker. */
let ledgerUrl = "";
/** Signing keys of the wallets of the tab, by hex-encoded public key. */
const wallets = new Map<string, Uint8Array>();
/** Public key of the wallet the page publishes contracts and calls scripts with. */
let wallet: string | undefined;

function send(r: LedgerWorkerResponse, transfer?: Transferable[]): void {
  self.postMessage(r, { transfer });
}

function stdout(text: string): void {
  send({ type: "stdout", text });
}

function stderr(text: string): void {
  send({ type: "stderr", text: text.endsWith("\n") ? text : `${text}\n` });
}

const encoder = new TextEncoder();
const decoder = new TextDecoder();

// ----------------------------------------------------------------------------
// Files

const root = new Directory([]);

/** Components of `path` from the root, which has no parent. */
function names(path: string): string[] {
  const resolved: string[] = [];
  for (const name of path.split("/")) {
    if (name === "..") {
      resolved.pop();
    } else if (name && name !== ".") {
      resolved.push(name);
    }
  }
  return resolved;
}

function lookup(path: string): Inode | undefined {
  let inode: Inode | undefined = root;
  for (const name of names(path)) {
    inode = inode instanceof Directory ? inode.contents.get(name) : undefined;
  }
  return inode;
}

function readFile(path: string): Uint8Array {
  const file = lookup(path);
  if (!(file instanceof File)) {
    throw new Error(`\`${path}\` not found, see \`ls\``);
  }
  return file.data;
}

function writeFile(path: string, data: Uint8Array): void {
  const parts = names(path);
  const name = parts.pop();
  if (!name) {
    throw new Error("missing file name");
  }
  let dir = root;
  for (const part of parts) {
    let child = dir.contents.get(part);
    if (!child) {
      child = new Directory([]);
      dir.contents.set(part, child);
    }
    if (!(child instanceof Directory)) {
      throw new Error(`\`${part}\` is not a directory`);
    }
    dir = child;
  }
  const file = dir.contents.get(name);
  if (file instanceof Directory) {
    throw new Error(`\`${path}\` is a directory`);
  }
  if (!(file instanceof File && file.data === data)) {
    dir.contents.set(name, new File(data));
  }
}

function removeFile(path: string): void {
  const parts = names(path);
  const name = parts.pop();
  const dir = lookup(parts.join("/"));
  if (!name || !(dir instanceof Directory) || !dir.contents.delete(name)) {
    throw new Error(`\`${path}\` not found, see \`ls\``);
  }
}

function files(dir = root, prefix = ""): [string, Uint8Array][] {
  return [...dir.contents]
    .sort(([a], [b]) => a.localeCompare(b))
    .flatMap(([name, inode]): [string, Uint8Array][] => {
      const path = `${prefix}${name}`;
      if (inode instanceof Directory) {
        return files(inode, `${path}/`);
      }
      return inode instanceof File ? [[path, inode.data]] : [];
    });
}

function sendFiles(): void {
  const all = files();
  const current = new Map(all);
  for (const [contract, { path, data }] of published) {
    if (current.get(path) !== data) {
      published.delete(contract);
    }
  }
  send({
    type: "files",
    paths: all.map(([path]) => path),
  });
}

// ----------------------------------------------------------------------------
// Keys

function hex(bytes: Uint8Array): string {
  return Array.from(bytes, (b) => b.toString(16).padStart(2, "0")).join("");
}

function unhex(s: string, len: number, what: string): Uint8Array {
  if (!new RegExp(`^[0-9a-fA-F]{${len * 2}}$`).test(s)) {
    throw new Error(`${what} is not a valid hex-encoded ${len} bytes`);
  }
  return Uint8Array.from(s.match(/../g)!, (b) => parseInt(b, 16));
}

async function publicKey(seed: Uint8Array): Promise<Uint8Array> {
  return offline((client) => client.publicKey(seed));
}

function signingWallet(): Uint8Array {
  const seed = wallet && wallets.get(wallet);
  if (!seed) {
    throw new Error(
      info.remote
        ? "import the secret key of a funded account of the remote ledger as a wallet"
        : "create a new wallet or import one",
    );
  }
  return seed;
}

function walletSeed(key: string): Uint8Array {
  const seed = wallets.get(key);
  if (!seed) {
    throw new Error(`\`${key}\` is not a wallet of this tab`);
  }
  return seed;
}

async function addWallet(seed: Uint8Array): Promise<void> {
  const key = hex(await publicKey(seed));
  wallets.set(key, seed);
  wallet = key;
}

// ----------------------------------------------------------------------------
// Ledger

function integer(s: string, what: string, bits: number, signed = false) {
  if (!(signed ? /^-?\d+$/ : /^\d+$/).test(s)) {
    throw new Error(`${what} is not a valid integer`);
  }
  const n = BigInt(s);
  if (n !== (signed ? BigInt.asIntN(bits, n) : BigInt.asUintN(bits, n))) {
    throw new Error(`${what} is out of range`);
  }
  return n;
}

function optional<T>(s: string, f: (s: string) => T): T | undefined {
  return s.trim() === "" ? undefined : f(s.trim());
}

/** Port to the in-browser ledger. */
let host: MessagePort | undefined;
/** Rejects each request waiting for a reply of `host`. */
const waiting = new Set<(err: unknown) => void>();
/** `generation` of the in-browser ledger the page is connected to, if any. */
let attached: number | undefined;
let ledger: Ledger | undefined;
let client: WasmClient | undefined;
let explorer: Explorer | undefined;
let info: NodeInfo = {
  running: false,
  url: ledgerUrl,
  remote: false,
  shared: false,
  config: DEFAULT_CONFIG,
};

function stopNode(): void {
  client?.dispose();
  attached = undefined;
  ledger = undefined;
  client = undefined;
  explorer = undefined;
  info = {
    ...info,
    running: false,
    url: ledgerUrl,
    remote: false,
    network: undefined,
    adminPublicKey: undefined,
    error: undefined,
  };
}

/** Connect the page to the ledger at `url`, sending requests through `fetch`. */
async function connect(
  url: string,
  fetch: typeof globalThis.fetch,
  admin: Uint8Array | undefined,
  fuel?: bigint,
): Promise<void> {
  const nextLedger = new Ledger(url, { fetch });
  let nextClient: WasmClient | undefined;
  let network: string;
  try {
    nextClient = await WasmClient.instantiate(
      await loadModule(starstreamLedgerWasm),
      url,
      { fetch, fuel },
    );
    network = await nextLedger.getNetworkName();
  } catch (err) {
    nextClient?.dispose();
    throw err;
  }
  stopNode();
  ledger = nextLedger;
  client = nextClient;
  explorer = new Explorer(nextLedger, network, admin && hex(admin));
  info = {
    ...info,
    running: true,
    network,
    adminPublicKey: admin && hex(admin),
    error: undefined,
  };
}

/** Stop using the active wallet if the ledger has no account for it. */
async function dropAccountlessWallet(): Promise<void> {
  if (!wallet) {
    return;
  }
  try {
    const key = unhex(wallet, 32, "wallet");
    if ((await running().ledger.getAccountBalance(key)) === undefined) {
      wallet = undefined;
    }
  } catch (err) {
    stderr(
      `error: failed to check the account of the wallet: ${errorMessage(err)}`,
    );
  }
}

async function connectRemote(url: string): Promise<void> {
  info = { ...info, error: undefined };
  try {
    const base = new URL(url.trim()).href;
    await connect(base, (input, init) => fetch(input, init), undefined);
    info = { ...info, url: base, remote: true };
    await dropAccountlessWallet();
  } catch (err) {
    info = { ...info, error: errorMessage(err) };
  }
  send({ type: "node", info });
}

/** Send `request` to the in-browser ledger. */
function toHost(request: LedgerHostRequest, transfer: Transferable[] = []) {
  if (!host) {
    throw new Error("the in-browser ledger is not initialized");
  }
  host.postMessage(request, transfer);
}

/** Send the request `f` makes to the in-browser ledger and return its reply. */
async function ask<T>(f: (port: MessagePort) => LedgerHostRequest): Promise<T> {
  const { port1, port2 } = new MessageChannel();
  try {
    toHost(f(port2), [port2]);
    const result = await new Promise<Reply<T>>((resolve, reject) => {
      waiting.add(reject);
      port1.onmessage = ({ data }) => {
        waiting.delete(reject);
        resolve(data);
      };
    });
    if ("error" in result) {
      throw new Error(result.error);
    }
    return result.value;
  } finally {
    port1.close();
  }
}

/** Send requests to the in-browser ledger over `host`. */
const hostFetch: typeof fetch = async (input, init) => {
  const request = new Request(input, init);
  const { signal } = request;
  const headers: [string, string][] = [];
  request.headers.forEach((value, name) => headers.push([name, value]));
  const body =
    request.method === "GET" || request.method === "HEAD"
      ? undefined
      : await request.arrayBuffer();
  signal.throwIfAborted();
  const { port1, port2 } = new MessageChannel();
  toHost(
    {
      type: "http",
      request: { method: request.method, url: request.url, headers, body },
      port: port2,
    },
    body ? [port2, body] : [port2],
  );
  const response = new Promise<HttpResponse>((resolve, reject) => {
    waiting.add(reject);
    port1.onmessage = ({ data }) => {
      waiting.delete(reject);
      resolve(data);
    };
    signal.addEventListener("abort", () => {
      waiting.delete(reject);
      port1.postMessage("abort");
      reject(signal.reason);
    });
  });
  try {
    const { status, headers, body } = await response;
    return new Response(body.byteLength > 0 ? body : null, {
      status,
      headers,
    });
  } finally {
    port1.close();
  }
};

/**
 * Connect the page to the in-browser ledger as of `status`, unless already,
 * and return whether it changed.
 */
async function attach(status: LedgerStatus): Promise<boolean> {
  if (!status.running) {
    stopNode();
    return true;
  }
  if (status.generation === attached) {
    return false;
  }
  await connect(
    "http://ledger/",
    hostFetch,
    status.admin,
    optional(status.config.fuel, (s) => integer(s, "fuel", 64)),
  );
  attached = status.generation;
  info = { ...info, url: ledgerUrl, remote: false, config: status.config };
  if (!status.loaded) {
    for (const seed of wallets.values()) {
      const account = await publicKey(seed);
      if ((await running().ledger.getAccountBalance(account)) === undefined) {
        await ask((port) => ({ type: "fund", account, port }));
      }
    }
  }
  await dropAccountlessWallet();
  return true;
}

/**
 * Start the in-browser ledger, from the ledger state `state` if given,
 * replacing the running one only if `restart`.
 */
async function startNode(
  config: NodeConfig,
  restart: boolean,
  state?: Uint8Array,
): Promise<void> {
  info = { ...info, error: undefined };
  try {
    const options = {
      network: config.network.trim() || "dev",
      state,
      fuel: optional(config.fuel, (s) => integer(s, "fuel", 64)),
      maxRequests: optional(config.maxRequests, (s) =>
        Number(integer(s, "maximum requests", 32)),
      ),
      cardanoBlockHeight: optional(config.cardanoBlockHeight, (s) =>
        integer(s, "Cardano block height", 64, true),
      ),
      cardanoCurrentSlot: optional(config.cardanoCurrentSlot, (s) =>
        integer(s, "Cardano current slot", 64, true),
      ),
    };
    const status = await ask<LedgerStatus>((port) => ({
      type: "start",
      config,
      options,
      restart,
      port,
    }));
    await attach(status);
  } catch (err) {
    info = { ...info, error: errorMessage(err) };
  }
  send({ type: "node", info });
}

/** Send requests to `ledgerUrl` to the in-browser ledger, others out. */
const ledgerFetch: typeof fetch = async (input, init) => {
  const request = new Request(input, init);
  if (!request.url.startsWith(ledgerUrl)) {
    return fetch(request);
  }
  return hostFetch(
    new Request(`http://ledger/${request.url.slice(ledgerUrl.length)}`, {
      method: request.method,
      headers: request.headers,
      body:
        request.method === "GET" || request.method === "HEAD"
          ? undefined
          : await request.arrayBuffer(),
      signal: request.signal,
    }),
  );
};

let controller = new AbortController();

function abortable(f: typeof fetch): typeof fetch {
  return (input, init) =>
    f(input, {
      ...init,
      signal: init?.signal
        ? AbortSignal.any([init.signal, controller.signal])
        : controller.signal,
    });
}

// ----------------------------------------------------------------------------
// Command line

const REDIRECT = Symbol(">");

function tokenize(line: string): (string | typeof REDIRECT)[] {
  const args: (string | typeof REDIRECT)[] = [];
  let arg: string | undefined;
  for (let i = 0; i < line.length; i++) {
    const c = line[i];
    if (/\s/.test(c) || c === ">") {
      if (arg !== undefined) {
        args.push(arg);
        arg = undefined;
      }
      if (c === ">") {
        args.push(REDIRECT);
      }
    } else if (c === "'") {
      const end = line.indexOf("'", i + 1);
      if (end < 0) {
        throw new Error("unterminated `'`");
      }
      arg = (arg ?? "") + line.slice(i + 1, end);
      i = end;
    } else if (c === '"') {
      arg ??= "";
      for (i++; line[i] !== '"'; i++) {
        if (i >= line.length) {
          throw new Error('unterminated `"`');
        }
        if (line[i] === "\\" && ['"', "\\"].includes(line[i + 1])) {
          i++;
        }
        arg += line[i];
      }
    } else if (c === "\\" && i + 1 < line.length) {
      arg = (arg ?? "") + line[++i];
    } else {
      arg = (arg ?? "") + c;
    }
  }
  if (arg !== undefined) {
    args.push(arg);
  }
  return args;
}

const USAGE = `Commands:
  starstream ARGS...  run the Starstream CLI, e.g. \`starstream --help\`,
                      \`starstream wasm -c FILE --output-component OUT\` or
                      \`starstream ledger network name\`
  ls                  list files
  cat PATH            print a file
  rm PATH             remove a file
  upload              add files from this computer
  download PATH       save a file to this computer
  echo ARGS...        print ARGS
  COMMAND > PATH      write the output of COMMAND to PATH
  clear               clear the screen

\`starstream ledger\` talks to the ledger configured in the panel, unless given
\`--url\`. Quote arguments with spaces or quotes, for example
\`'"text"'\`.
`;

class Exit extends Error {
  constructor(readonly code: number) {
    super(`exited with code ${code}`);
  }
}

function path(argv: string[]): string {
  if (argv.length !== 2) {
    throw new Error(`\`${argv[0]}\` takes exactly one path`);
  }
  return argv[1];
}

async function run(
  argv: string[],
  out: (data: Uint8Array) => void,
  err: (text: string) => void,
  fetch: typeof globalThis.fetch,
): Promise<void> {
  const [command, ...args] = argv;
  switch (command) {
    case "help":
      return out(encoder.encode(USAGE));
    case "echo":
      return out(encoder.encode(`${args.join(" ")}\n`));
    case "ls":
      return out(
        encoder.encode(
          files()
            .map(
              ([path, data]) =>
                `${String(data.length).padStart(10)}  ${path}\n`,
            )
            .join(""),
        ),
      );
    case "cat":
      return out(readFile(path(argv)));
    case "rm":
      return removeFile(path(argv));
    case "download": {
      const name = path(argv);
      const data = readFile(name).slice();
      return send({ type: "download", path: name, data }, [data.buffer]);
    }
    case "starstream": {
      const errors = new TextDecoder();
      let code: number;
      try {
        code = await runStarstream(await loadModule(starstreamWasm), args, {
          dir: root,
          env: { STARSTREAM_LEDGER_URL: info.url },
          fetch,
          stdout: out,
          stderr: (data) => err(errors.decode(data, { stream: true })),
        });
      } finally {
        err(errors.decode());
      }
      if (code !== 0) {
        throw new Exit(code);
      }
      return;
    }
    case "clear":
    case "upload":
      throw new Error(`\`${command}\` takes no arguments`);
  }
  throw new Error(`command not found: \`${command}\`, see \`help\``);
}

async function exec(line: string): Promise<void> {
  const tokens = tokenize(line);
  const i = tokens.indexOf(REDIRECT);
  const argv = tokens
    .slice(0, i < 0 ? undefined : i)
    .filter((token) => typeof token === "string");
  if (argv.length === 0) {
    return;
  }
  let redirect: string | undefined;
  if (i >= 0) {
    const path = tokens[i + 1];
    if (tokens.length !== i + 2 || typeof path !== "string") {
      throw new Error("`>` must be followed by a single path");
    }
    redirect = path;
    writeFile(redirect, new Uint8Array());
  }
  const chunks: Uint8Array[] = [];
  const text = new TextDecoder();
  let last = "\n";
  const show = (s: string) => {
    if (s) {
      last = s;
      stdout(s);
    }
  };
  try {
    await run(
      argv,
      redirect
        ? (data) => chunks.push(data.slice())
        : (data) => show(text.decode(data, { stream: true })),
      (text) => {
        if (text) {
          last = text;
          send({ type: "stderr", text });
        }
      },
      abortable(ledgerFetch),
    );
  } finally {
    if (redirect) {
      const data = new Uint8Array(
        chunks.reduce((len, chunk) => len + chunk.length, 0),
      );
      let offset = 0;
      for (const chunk of chunks) {
        data.set(chunk, offset);
        offset += chunk.length;
      }
      writeFile(redirect, data);
    } else {
      show(text.decode());
    }
    if (!last.endsWith("\n")) {
      stdout("\n");
    }
  }
}

/** `exec` requests received. */
let execs = 0;
/** The last `exec` request cancelled, which is skipped if it has not started. */
let cancelled = 0;

async function handle(
  f: () => Promise<void>,
  command: number,
  exec?: number,
): Promise<void> {
  controller = new AbortController();
  if (exec !== undefined && exec === cancelled) {
    controller.abort();
  }
  try {
    if (!controller.signal.aborted) {
      await f();
    }
  } catch (err) {
    if (!controller.signal.aborted && !(err instanceof Exit)) {
      stderr(`error: ${errorMessage(err)}`);
    }
  }
  sendFiles();
  send({ type: "done", command });
}

// ----------------------------------------------------------------------------
// Page actions

type ExplorerMessage = Extract<LedgerWorkerResponse, { type: "explorer" }>;

/**
 * Contracts published from the page, by digest, with the data of their
 * component then, so that they stop being ones once overwritten.
 */
const published = new Map<string, Published & { data: Uint8Array }>();

function running(): { ledger: Ledger; client: WasmClient } {
  if (!ledger || !client) {
    throw new Error("not connected to a ledger");
  }
  return { ledger, client };
}

/** Client describing components and deriving keys, which sends no requests. */
let offlineClient: Promise<WasmClient> | undefined;

async function offline<T>(f: (client: WasmClient) => T): Promise<Awaited<T>> {
  const current = (offlineClient ??= (async () =>
    WasmClient.instantiate(
      await loadModule(starstreamLedgerWasm),
      "http://ledger/",
      { fetch: () => Promise.reject(new Error("offline")) },
    ))());
  try {
    return await f(await current);
  } catch (err) {
    if (offlineClient === current) {
      offlineClient = undefined;
    }
    throw err;
  }
}

async function compile(path: string): Promise<Uint8Array> {
  const compiler = await WasmCompiler.instantiate(
    await loadModule(starstreamCompilerWasm),
  );
  const sources = Object.fromEntries(
    files().filter(
      ([path]) => path.endsWith(".star") || path.endsWith(".wasm"),
    ),
  );
  const { component } = compiler.compile(path, sources);
  return component;
}

/**
 * Publish `files`, compiling Starstream sources first, and return their
 * digests. Files another of the sources imports are only written, where it
 * imports them from.
 */
async function publish(
  files: { name: string; data: Uint8Array }[],
): Promise<string[]> {
  const { ledger, client } = running();
  const key = signingWallet();
  const named = files.map(({ name, data }) => ({
    path: name.split("/").pop()!,
    data,
  }));
  for (const { path } of named) {
    if (!path.endsWith(".star") && !path.endsWith(".wasm")) {
      throw new Error(
        `\`${path}\` is neither a Starstream source (.star) nor a component (.wasm)`,
      );
    }
  }
  const sources = new Map(named.map(({ path, data }) => [path, data] as const));
  const imports = (path: string): string[] =>
    path.endsWith(".star")
      ? Array.from(
          decoder.decode(sources.get(path)).matchAll(/from\s+"([^"]+)"/g),
          ([, from]) => from,
        )
      : [];
  const imported = new Set(
    named.flatMap(({ path }) =>
      imports(path).map((from) => from.split("/").pop()!),
    ),
  );
  const written = new Map(
    named
      .filter(({ path }) => !imported.has(path))
      .map(({ path }) => [path, path] as const),
  );
  for (const [path, at] of written) {
    for (const from of imports(path)) {
      const name = from.split("/").pop()!;
      if (!sources.has(name)) {
        continue;
      }
      const target = names(`${at}/../${from}`).join("/");
      const previous = written.get(name);
      if (previous === undefined) {
        written.set(name, target);
      } else if (previous !== target) {
        throw new Error(
          `\`${name}\` is imported both from \`${previous}\` and \`${target}\``,
        );
      }
    }
  }
  const unplaced = named.find(({ path }) => !written.has(path));
  if (unplaced) {
    throw new Error(
      `\`${unplaced.path}\` is imported only by sources it imports itself`,
    );
  }
  for (const { path, data } of named) {
    const at = written.get(path)!;
    writeFile(at, data);
  }
  sendFiles();
  const digests = [];
  for (const { path, data } of named.filter(
    ({ path }) => !imported.has(path),
  )) {
    let wasm = path;
    let component = data;
    if (path.endsWith(".star")) {
      wasm = `${path.slice(0, -".star".length)}.wasm`;
      component = await compile(path);
      writeFile(wasm, component);
      sendFiles();
    }
    let bytes = await digest(component);
    if (!(await ledger.getContractEnvelope(bytes))) {
      bytes = await client.publishContract(key, component);
    }
    const contract = encodeDigest(bytes);
    published.set(contract, { path: wasm, data: readFile(wasm) });
    digests.push(contract);
  }
  return digests;
}

function func({ name, params, result, unsupported }: Signature): Func {
  return {
    name,
    params: params.map(({ name, ty }) => ({
      name,
      ty,
      utxo: ty === TransactionInput,
    })),
    result,
    resultUtxo: result === UtxoOutput,
    unsupported,
  };
}

async function perform(call: LedgerCall): Promise<unknown> {
  switch (call.op) {
    case "publish":
      return publish(call.files);
    case "publishFile":
      return publish([{ name: call.path, data: readFile(call.path) }]);
    case "newWallet": {
      if (info.remote) {
        throw new Error("only the in-browser ledger can fund a new wallet");
      }
      const seed = crypto.getRandomValues(new Uint8Array(32));
      const account = await publicKey(seed);
      await ask((port) => ({ type: "fund", account, port }));
      await addWallet(seed);
      return undefined;
    }
    case "importWallet":
      await addWallet(unhex(decoder.decode(call.key).trim(), 32, "wallet key"));
      return undefined;
    case "useWallet":
      walletSeed(call.key);
      wallet = call.key;
      return undefined;
    case "exportWallet": {
      const data = encoder.encode(`${hex(walletSeed(call.key))}\n`);
      send(
        { type: "download", path: `wallet-${call.key.slice(0, 8)}.key`, data },
        [data.buffer],
      );
      return undefined;
    }
    case "script": {
      const { client } = running();
      const key = signingWallet();
      const signer = client.publicKey(key);
      const { transaction, result } = await client.callCoordinationScript(
        parseDigest(call.contract),
        call.script,
        call.args,
        info.remote
          ? { signer }
          : {
              signer,
              cardanoBlockHeight: optional(
                info.config.cardanoBlockHeight,
                (s) => integer(s, "Cardano block height", 64, true),
              ),
              cardanoCurrentSlot: optional(
                info.config.cardanoCurrentSlot,
                (s) => integer(s, "Cardano current slot", 64, true),
              ),
            },
      );
      return {
        transaction: encodeDigest(
          await client.submitTransaction(key, transaction),
        ),
        result,
      };
    }
    case "scripts": {
      const scripts = await running().client.getCoordinationScripts(
        parseDigest(call.contract),
      );
      return scripts.map(func);
    }
    case "utxoMethods": {
      const methods = await running().client.getUtxoMethods(
        parseDigest(call.contract),
        call.instance,
      );
      return methods.map(func);
    }
    case "utxo":
      return running().ledger.callUtxoMethod(
        call.utxo,
        call.method,
        call.ty,
        call.args,
      );
    case "download": {
      const data = await running().ledger.getContractWasm(
        parseDigest(call.contract),
      );
      if (!data) {
        throw new Error(`contract \`${call.contract}\` not found`);
      }
      const bytes = data.slice();
      send({ type: "download", path: `${call.contract}.wasm`, data: bytes }, [
        bytes.buffer,
      ]);
      return undefined;
    }
    case "exportState": {
      const data = await running().ledger.exportState();
      send({ type: "download", path: "ledger.state", data }, [data.buffer]);
      return undefined;
    }
  }
}

function isWrite(call: LedgerCall): boolean {
  return (
    call.op === "publish" ||
    call.op === "publishFile" ||
    call.op === "newWallet" ||
    call.op === "importWallet" ||
    call.op === "useWallet" ||
    call.op === "script"
  );
}

async function explore(): Promise<ExplorerMessage | undefined> {
  const message: ExplorerMessage = {
    type: "explorer",
    state: undefined,
    wallets: [...wallets.keys()],
    wallet,
    published: Object.fromEntries(
      [...published].map(([contract, { path }]) => [contract, { path }]),
    ),
  };
  const current = explorer;
  try {
    message.state = await current?.state();
  } catch (err) {
    message.error = errorMessage(err);
  }
  if (explorer !== current) {
    return undefined;
  }
  return message;
}

function reply(id: number, f: () => Promise<unknown>): Promise<void> {
  return f().then(
    (result) => send({ type: "reply", id, result }),
    (err: unknown) => send({ type: "reply", id, error: errorMessage(err) }),
  );
}

let queue = Promise.resolve();
let refreshing = false;
let stale = false;

function refresh(): void {
  if (refreshing) {
    stale = true;
    return;
  }
  refreshing = true;
  stale = false;
  void explore()
    .then((message) => {
      if (message) {
        send(message);
      } else {
        stale = true;
      }
    })
    .finally(() => {
      refreshing = false;
      if (stale) {
        refresh();
      }
    });
}

function enqueue(f: () => Promise<void>): void {
  queue = queue.then(f).catch((err: unknown) => {
    stderr(`error: ${errorMessage(err)}`);
  });
}

/** Reach the in-browser ledger over `port`, or run it here without one. */
function listen(port?: MessagePort): void {
  info = { ...info, shared: port !== undefined };
  if (port) {
    host = port;
  } else {
    const { port1, port2 } = new MessageChannel();
    addTab(port2);
    host = port1;
  }
  host.addEventListener(
    "message",
    ({ data }: MessageEvent<LedgerHostResponse>) => {
      if (data.type === "changed") {
        if (!info.remote) {
          refresh();
        }
        return;
      }
      enqueue(async () => {
        if (info.remote) {
          return;
        }
        try {
          if (!(await attach(data.status))) {
            return;
          }
        } catch (err) {
          info = { ...info, error: errorMessage(err) };
        }
        send({ type: "node", info });
      });
    },
  );
  host.start();
}

self.addEventListener("message", ({ data }: { data: LedgerWorkerRequest }) => {
  switch (data.type) {
    case "cancel":
      cancelled = execs;
      controller.abort();
      return;
    case "http":
      void serve(ledgerFetch, data.request, data.port);
      return;
    case "download": {
      const file = lookup(data.path);
      if (file instanceof File) {
        const bytes = file.data.slice();
        send({ type: "download", path: data.path, data: bytes }, [
          bytes.buffer,
        ]);
      }
      return;
    }
    case "explore":
      refresh();
      return;
    case "sync":
      send({ type: "node", info });
      sendFiles();
      refresh();
      return;
    case "call": {
      const { id, call } = data;
      if (isWrite(call)) {
        enqueue(async () => {
          await reply(id, () => perform(call));
          refresh();
        });
      } else {
        void reply(id, () => perform(call));
      }
      return;
    }
    case "init":
      ledgerUrl = new URL(data.path, self.location.origin).href;
      info = { ...info, url: ledgerUrl };
      listen(data.host);
      enqueue(() => startNode(DEFAULT_CONFIG, false));
      return;
    case "hostError":
      host?.close();
      for (const reject of waiting) {
        reject(new Error("the shared in-browser ledger failed to load"));
      }
      waiting.clear();
      attached = undefined;
      listen();
      enqueue(async () => {
        if (!info.remote) {
          await startNode(DEFAULT_CONFIG, false);
        }
      });
      return;
    case "start":
      enqueue(() =>
        startNode(
          data.config,
          data.state !== undefined ||
            attached !== undefined ||
            JSON.stringify(data.config) !== JSON.stringify(info.config),
          data.state,
        ),
      );
      return;
    case "connect":
      enqueue(() => connectRemote(data.url));
      return;
    case "stop":
      enqueue(async () => toHost({ type: "stop" }));
      return;
    case "upload":
      enqueue(() =>
        handle(async () => {
          for (const { path, data: bytes } of data.files) {
            writeFile(path, bytes);
            stderr(`added \`${path}\``);
          }
        }, data.command),
      );
      return;
    case "exec": {
      const id = ++execs;
      enqueue(() => handle(() => exec(data.line), data.command, id));
    }
  }
});
