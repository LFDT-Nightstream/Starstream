import Layout from "@theme/Layout";
import useBaseUrl from "@docusaurus/useBaseUrl";
import { useCallback, useEffect, useRef, useState } from "react";
import { Details, type Call } from "../components/ledger/Details";
import { NodeSettings } from "../components/ledger/NodeSettings";
import { Tables } from "../components/ledger/Tables";
import { Terminal } from "../components/ledger/Terminal";
import { WalletMenu } from "../components/ledger/WalletMenu";
import type { Selection } from "../components/ledger/format";
import styles from "../components/ledger/styles.module.css";
import type { NodeConfig } from "../ledger-config";
import requireHashPreimage from "file-loader!../../../examples/require_hash_preimage.star";
import score from "file-loader!../../../examples/score.star";
import sha256lib from "file-loader!../../../target/wasm32-unknown-unknown/release/sha256lib.wasm";
import type {
  HttpResponse,
  LedgerCall,
  LedgerWorkerRequest,
  LedgerWorkerResponse,
  NodeInfo,
} from "../ledger.worker";
import type { LedgerTabMessage } from "../ledger.shared";

const REFRESH_INTERVAL = 2000;
/**
 * Examples of the repository the page can run, by file name, with the URLs of
 * their files by name.
 */
const EXAMPLES: Record<string, Record<string, string>> = {
  "score.star": { "score.star": score },
  "require_hash_preimage.star": {
    "require_hash_preimage.star": requireHashPreimage,
    "sha256lib.wasm": sha256lib,
  },
};

type ExplorerMessage = Extract<LedgerWorkerResponse, { type: "explorer" }>;
type Panel = "details" | "node";

function unavailable(text: string): HttpResponse {
  const body = new TextEncoder().encode(text).buffer as ArrayBuffer;
  return { status: 503, headers: [], body };
}

function post(
  worker: Worker | undefined,
  request: LedgerWorkerRequest,
  transfer: Transferable[] = [],
): void {
  worker?.postMessage(request, transfer);
}

function download(path: string, data: Uint8Array<ArrayBuffer>): void {
  const url = URL.createObjectURL(new Blob([data]));
  const a = document.createElement("a");
  a.href = url;
  a.download = path.split("/").pop() ?? path;
  a.click();
  setTimeout(() => URL.revokeObjectURL(url), 40_000);
}

/** Ledger worker of a tab, which outlives the page across in-site navigation. */
interface Tab {
  worker: Worker;
  /** Why the service worker failed to register, if it did. */
  serviceWorkerError?: string;
  replies: Map<number, { resolve(v: unknown): void; reject(e: Error): void }>;
  nextId: number;
}

let tab: Promise<Tab> | undefined;

async function clientId(serviceWorker: string): Promise<string> {
  if (!("serviceWorker" in navigator)) {
    return crypto.randomUUID();
  }
  await navigator.serviceWorker.register(serviceWorker, { scope: "/" });
  const { active } = await navigator.serviceWorker.ready;
  return new Promise<string>((resolve) => {
    const ask = (sw: ServiceWorker | null) => {
      const { port1, port2 } = new MessageChannel();
      port1.onmessage = ({ data }) => {
        navigator.serviceWorker.removeEventListener(
          "controllerchange",
          onControllerChange,
        );
        resolve(data);
      };
      sw?.postMessage({ type: "client-id" }, [port2]);
    };
    const onControllerChange = () => ask(navigator.serviceWorker.controller);
    navigator.serviceWorker.addEventListener(
      "controllerchange",
      onControllerChange,
    );
    ask(active);
  });
}

async function openTab(serviceWorker: string): Promise<Tab> {
  let serviceWorkerError: string | undefined;
  const id = await clientId(serviceWorker).catch((err: unknown) => {
    serviceWorkerError = String(err);
    return crypto.randomUUID();
  });
  const ledgerPath = `/ledger-node/${id}/${crypto.randomUUID()}/`;
  const worker = new Worker(new URL("../ledger.worker", import.meta.url));
  const replies: Tab["replies"] = new Map();
  worker.addEventListener(
    "message",
    ({ data }: { data: LedgerWorkerResponse }) => {
      switch (data.type) {
        case "download":
          download(data.path, data.data as Uint8Array<ArrayBuffer>);
          return;
        case "reply": {
          const reply = replies.get(data.id);
          replies.delete(data.id);
          if (data.error !== undefined) {
            reply?.reject(new Error(data.error));
          } else {
            reply?.resolve(data.result);
          }
        }
      }
    },
  );
  let shared: SharedWorker | undefined;
  try {
    shared = new SharedWorker(new URL("../ledger.shared", import.meta.url));
  } catch {
    shared = undefined;
  }
  shared?.addEventListener("error", () => post(worker, { type: "hostError" }));
  let host: MessagePort | undefined;
  if (shared) {
    const { port1, port2 } = new MessageChannel();
    shared.port.postMessage(
      { type: "connect", port: port2 } satisfies LedgerTabMessage,
      [port2],
    );
    host = port1;
  }
  post(worker, { type: "init", path: ledgerPath, host }, host ? [host] : []);
  window.addEventListener("pagehide", (e) => {
    if (!e.persisted) {
      shared?.port.postMessage({
        type: "disconnect",
      } satisfies LedgerTabMessage);
    }
  });
  if ("serviceWorker" in navigator) {
    const respond = (port: MessagePort, response: HttpResponse) =>
      port.postMessage(response, [response.body]);
    navigator.serviceWorker.addEventListener(
      "message",
      ({ data, ports: [port] }: MessageEvent) => {
        if (data?.type !== "ledger-request" || !port) {
          return;
        }
        port.postMessage({ ack: true });
        if (!new URL(data.request.url).pathname.startsWith(ledgerPath)) {
          respond(port, unavailable("the ledger at this URL was replaced"));
          return;
        }
        const { port1, port2 } = new MessageChannel();
        port1.onmessage = ({ data }) => respond(port, data);
        post(worker, { type: "http", request: data.request, port: port2 }, [
          port2,
        ]);
      },
    );
    navigator.serviceWorker.startMessages();
  }
  return { worker, serviceWorkerError, replies, nextId: 0 };
}

function Explorer() {
  const serviceWorker = useBaseUrl("/ledger-sw.js");
  const [current, setCurrent] = useState<Tab>();
  const [info, setInfo] = useState<NodeInfo>();
  const [explorer, setExplorer] = useState<ExplorerMessage>();
  const [wallets, setWallets] = useState<string[]>([]);
  const [wallet, setWallet] = useState<string>();
  const [files, setFiles] = useState<string[]>([]);
  const [selection, setSelection] = useState<Selection>();
  const [panel, setPanel] = useState<Panel>("details");
  const [terminal, setTerminal] = useState(false);
  const [terminalUsed, setTerminalUsed] = useState(false);
  const [dragging, setDragging] = useState(0);
  const [publishing, setPublishing] = useState(false);
  const [funding, setFunding] = useState(false);
  const [error, setError] = useState<string>();
  const picker = useRef<HTMLInputElement>(null);
  const keyPicker = useRef<HTMLInputElement>(null);
  const worker = current?.worker;

  useEffect(() => {
    const reattach = tab !== undefined;
    tab ??= openTab(serviceWorker);
    const onMessage = ({ data }: { data: LedgerWorkerResponse }) => {
      switch (data.type) {
        case "node":
          setInfo(data.info);
          if (!data.info.error) {
            setExplorer(undefined);
            setSelection(undefined);
            setError(undefined);
          }
          return;
        case "explorer":
          setWallets(data.wallets);
          setWallet(data.wallet);
          setExplorer((explorer) =>
            explorer && data.state === undefined && data.error !== undefined
              ? { ...data, state: explorer.state }
              : data,
          );
          return;
        case "files":
          setFiles(data.paths);
      }
    };
    let attached: Worker | undefined;
    let unmounted = false;
    void tab.then(
      (t) => {
        if (unmounted) {
          return;
        }
        attached = t.worker;
        attached.addEventListener("message", onMessage);
        setCurrent(t);
        if (reattach) {
          post(attached, { type: "sync" });
        }
      },
      (err: unknown) => {
        tab = undefined;
        if (!unmounted) {
          setError(err instanceof Error ? err.message : String(err));
        }
      },
    );
    return () => {
      unmounted = true;
      attached?.removeEventListener("message", onMessage);
    };
  }, [serviceWorker]);

  const call: Call = useCallback(
    (request) =>
      new Promise((resolve, reject) => {
        if (!current) {
          reject(new Error("the ledger is not ready"));
          return;
        }
        const id = current.nextId++;
        current.replies.set(id, { resolve, reject });
        post(current.worker, { type: "call", id, call: request });
      }),
    [current],
  );

  const perform = (request: LedgerCall) => {
    call(request).catch((err: unknown) =>
      setError(err instanceof Error ? err.message : String(err)),
    );
  };

  useEffect(() => {
    if (!info?.running) {
      setExplorer(undefined);
      setSelection(undefined);
      return;
    }
    const refresh = () => post(worker, { type: "explore" });
    refresh();
    const timer = setInterval(refresh, REFRESH_INTERVAL);
    return () => clearInterval(timer);
  }, [info, worker]);

  const publish = async (list: FileList | File[]) => {
    if (!list.length) {
      return;
    }
    setPublishing(true);
    setError(undefined);
    try {
      const files = await Promise.all(
        Array.from(list, async (file) => ({
          name: file.name,
          data: new Uint8Array(await file.arrayBuffer()),
        })),
      );
      const digests = (await call({ op: "publish", files })) as string[];
      const last = digests.at(-1);
      if (last) {
        setSelection({ kind: "contract", digest: last });
        setPanel("details");
      }
    } catch (err) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setPublishing(false);
    }
  };

  const publishExample = async (example: string) => {
    setPublishing(true);
    setError(undefined);
    try {
      const files = await Promise.all(
        Object.entries(EXAMPLES[example]).map(async ([name, url]) => {
          const res = await fetch(url);
          if (!res.ok) {
            throw new Error(`failed to fetch \`${name}\`: ${res.status}`);
          }
          return new File([await res.arrayBuffer()], name);
        }),
      );
      await publish(files);
    } catch (err) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setPublishing(false);
    }
  };

  const newWallet = async () => {
    setFunding(true);
    setError(undefined);
    try {
      await call({ op: "newWallet" });
    } catch (err) {
      setError(err instanceof Error ? err.message : String(err));
    } finally {
      setFunding(false);
    }
  };

  const importKey = async (file: File) => {
    setError(undefined);
    try {
      await call({
        op: "importWallet",
        key: new Uint8Array(await file.arrayBuffer()),
      });
    } catch (err) {
      setError(err instanceof Error ? err.message : String(err));
    }
  };

  const state = explorer?.state;
  const select = (s: Selection) => {
    setSelection(s);
    setPanel("details");
  };

  return (
    <div
      className={styles.page}
      onDragEnter={(e) => {
        if (e.dataTransfer.types.includes("Files")) {
          e.preventDefault();
          setDragging((n) => n + 1);
        }
      }}
      onDragOver={(e) => {
        if (e.dataTransfer.types.includes("Files")) {
          e.preventDefault();
          e.dataTransfer.dropEffect = "copy";
        }
      }}
      onDragLeave={() => setDragging((n) => Math.max(0, n - 1))}
      onDrop={(e) => {
        e.preventDefault();
        setDragging(0);
        if (info?.running && !publishing) {
          void publish(e.dataTransfer.files);
        }
      }}
    >
      <header className={styles.toolbar}>
        <h1>Ledger</h1>
        <button
          className={
            info?.running
              ? styles.statusRunning
              : info?.error
                ? styles.statusError
                : styles.status
          }
          title={info?.running ? info.url : (info?.error ?? info?.url)}
          onClick={() => setPanel("node")}
        >
          {info?.running
            ? `${info.remote ? new URL(info.url).host : "in-browser"} · ${info.network} · height ${state ? String(state.height) : "…"}`
            : info?.error
              ? "failed"
              : info
                ? "stopped"
                : "starting…"}
        </button>
        <span className={styles.spacer} />
        <WalletMenu
          wallets={wallets}
          wallet={wallet}
          accounts={state?.accounts}
          remote={info?.remote ?? false}
          running={info?.running ?? false}
          funding={funding}
          onNew={() => void newWallet()}
          onImport={() => keyPicker.current?.click()}
          onUse={(key) => perform({ op: "useWallet", key })}
          onExport={(key) => perform({ op: "exportWallet", key })}
          onShow={(key) => select({ kind: "account", key })}
        />
        <input
          ref={keyPicker}
          type="file"
          hidden
          onChange={(e) => {
            const file = e.target.files?.[0];
            e.target.value = "";
            if (file) {
              void importKey(file);
            }
          }}
        />
        <span className={styles.group}>
          <select
            className={styles.examples}
            value=""
            disabled={!info?.running || publishing}
            onChange={(e) => void publishExample(e.target.value)}
          >
            <option value="" disabled>
              Publish an example…
            </option>
            {Object.keys(EXAMPLES).map((name) => (
              <option key={name}>{name}</option>
            ))}
          </select>
          <button
            className="button button--sm button--primary"
            disabled={!info?.running || publishing}
            onClick={() => picker.current?.click()}
          >
            {publishing ? "Publishing…" : "Publish contract"}
          </button>
          <input
            ref={picker}
            type="file"
            accept=".star,.wasm"
            multiple
            hidden
            onChange={(e) => {
              const files = Array.from(e.target.files ?? []);
              e.target.value = "";
              void publish(files);
            }}
          />
        </span>
        <button
          className={`button button--sm ${terminal ? "button--primary" : "button--secondary"}`}
          aria-pressed={terminal}
          onClick={() => {
            setTerminal((open) => !open);
            setTerminalUsed(true);
          }}
        >
          Terminal
        </button>
      </header>

      {error ? (
        <div className={`alert alert--danger ${styles.banner}`}>
          <button
            className="clean-btn close"
            aria-label="Dismiss"
            onClick={() => setError(undefined)}
          >
            ×
          </button>
          <pre>{error}</pre>
        </div>
      ) : null}
      {current?.serviceWorkerError ? (
        <div className={`alert alert--warning ${styles.banner}`}>
          failed to register the service worker: {current.serviceWorkerError}
        </div>
      ) : null}
      {explorer?.error ? (
        <div className={`alert alert--warning ${styles.banner}`}>
          failed to read the ledger: {explorer.error}
        </div>
      ) : null}

      <div className={styles.main}>
        <section className={styles.content}>
          {state ? (
            <Tables
              state={state}
              wallets={wallets}
              wallet={wallet}
              files={files}
              selection={selection}
              onSelect={select}
              onDownload={(path) => post(worker, { type: "download", path })}
            />
          ) : (
            <div className={styles.empty}>
              <p>
                {info?.running
                  ? "Reading the ledger…"
                  : info?.error
                    ? "The ledger failed to start, see the node settings."
                    : info
                      ? "The ledger is stopped, start it in the node settings."
                      : "Starting an in-browser ledger…"}
              </p>
            </div>
          )}
        </section>

        <aside className={styles.sidebar}>
          <div className={styles.tabs} role="tablist">
            {(
              [
                ["details", "Details"],
                ["node", "Node"],
              ] as [Panel, string][]
            ).map(([id, label]) => (
              <button
                key={id}
                role="tab"
                aria-selected={panel === id}
                className={panel === id ? styles.tabActive : styles.tab}
                onClick={() => setPanel(id)}
              >
                {label}
              </button>
            ))}
          </div>
          <div className={styles.panel}>
            {panel === "details" && state ? (
              <Details
                selection={selection}
                state={state}
                wallets={wallets}
                published={explorer?.published ?? {}}
                call={call}
                perform={perform}
                onSelect={select}
              />
            ) : null}
            <div hidden={panel !== "node"}>
              <NodeSettings
                info={info}
                onStart={(config: NodeConfig) =>
                  post(worker, { type: "start", config })
                }
                onStop={() => post(worker, { type: "stop" })}
                onConnect={(url) => post(worker, { type: "connect", url })}
                onLoad={(config, state) =>
                  post(worker, { type: "start", config, state }, [state.buffer])
                }
                onExport={() => perform({ op: "exportState" })}
              />
            </div>
          </div>
        </aside>
      </div>

      {worker && terminalUsed ? (
        <Terminal worker={worker} open={terminal} />
      ) : null}

      {dragging > 0 ? (
        <div className={styles.dropzone}>
          <p>
            Drop a Starstream source (<code>.star</code>) or a component (
            <code>.wasm</code>) to publish it
          </p>
        </div>
      ) : null}
    </div>
  );
}

export default function LedgerPage() {
  const [jspi, setJspi] = useState<boolean>();
  useEffect(() => setJspi("Suspending" in WebAssembly), []);
  return (
    <Layout
      title="Ledger"
      description="Explore a Starstream ledger running in the browser"
      noFooter
    >
      {jspi ? (
        <Explorer />
      ) : jspi === false ? (
        <main className="container margin-vert--xl">
          <h1>Ledger</h1>
          <p>
            This browser does not support JSPI (
            <code>WebAssembly.Suspending</code>), which the in-browser ledger
            requires.
          </p>
        </main>
      ) : null}
    </Layout>
  );
}
