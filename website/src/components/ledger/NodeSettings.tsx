import { useEffect, useRef, useState, type ReactNode } from "react";
import { DEFAULT_CONFIG, type NodeConfig } from "../../ledger-config";
import type { NodeInfo } from "../../ledger.worker";
import styles from "./styles.module.css";

function Copyable({ label, value }: { label: string; value?: string }) {
  return (
    <div className={styles.value}>
      <span>{label}</span>
      <code>{value ?? "-"}</code>
      <button
        className="button button--sm button--secondary"
        disabled={!value}
        onClick={() => void navigator.clipboard.writeText(value ?? "")}
      >
        Copy
      </button>
    </div>
  );
}

function Field({ label, children }: { label: string; children: ReactNode }) {
  return (
    <label className={styles.field}>
      <span>{label}</span>
      {children}
    </label>
  );
}

function TextField({
  label,
  value,
  onChange,
}: {
  label: string;
  value: string;
  onChange: (value: string) => void;
}) {
  return (
    <Field label={label}>
      <input value={value} onChange={(e) => onChange(e.target.value)} />
    </Field>
  );
}

/** Status and configuration of the ledger the page is connected to. */
export function NodeSettings({
  info,
  onStart,
  onStop,
  onConnect,
  onLoad,
  onExport,
}: {
  info: NodeInfo | undefined;
  onStart: (config: NodeConfig) => void;
  onStop: () => void;
  onConnect: (url: string) => void;
  onLoad: (config: NodeConfig, state: Uint8Array) => void;
  onExport: () => void;
}) {
  const statePicker = useRef<HTMLInputElement>(null);
  const [remote, setRemote] = useState(info?.remote ?? false);
  const [url, setUrl] = useState(info?.remote ? info.url : "");
  const [config, setConfig] = useState<NodeConfig>(
    info?.config ?? DEFAULT_CONFIG,
  );
  useEffect(() => {
    if (info?.running && !info.error) {
      setRemote(info.remote);
      if (info.remote) {
        setUrl(info.url);
      } else {
        setConfig(info.config);
      }
    }
  }, [info]);
  const set = (key: keyof NodeConfig) => (value: string) =>
    setConfig((config) => ({ ...config, [key]: value }));
  const running = info?.running ?? false;

  return (
    <div>
      <div className={styles.segmented} role="tablist">
        {(
          [
            [false, "In-browser node"],
            [true, "Remote ledger"],
          ] as const
        ).map(([value, label]) => (
          <button
            key={label}
            role="tab"
            aria-selected={remote === value}
            className={remote === value ? styles.segmentActive : styles.segment}
            onClick={() => setRemote(value)}
          >
            {label}
          </button>
        ))}
      </div>

      {info?.error ? (
        <div className="alert alert--danger margin-vert--sm">{info.error}</div>
      ) : null}

      {remote ? (
        <form
          className={styles.section}
          onSubmit={(e) => {
            e.preventDefault();
            onConnect(url);
          }}
        >
          <Field label="Ledger URL">
            <input
              value={url}
              placeholder="http://localhost:9000/"
              onChange={(e) => setUrl(e.target.value)}
            />
          </Field>
          <div className={styles.actions}>
            <button
              className="button button--sm button--primary"
              disabled={!info || !url.trim()}
            >
              {running && info?.remote ? "Reconnect" : "Connect"}
            </button>
          </div>
          <p className={styles.hint}>
            The page sends its requests to the ledger from this browser, so the
            ledger must allow cross-origin requests, like{" "}
            <code>starstream node</code> does.
          </p>
        </form>
      ) : (
        <>
          <div className={styles.section}>
            <div className={styles.actions}>
              <button
                className="button button--sm button--primary"
                disabled={!info}
                onClick={() => onStart(config)}
              >
                {running && !info?.remote ? "Restart" : "Start"}
              </button>
              <button
                className="button button--sm button--secondary"
                disabled={!running || info?.remote}
                onClick={onStop}
              >
                Stop
              </button>
              <button
                className="button button--sm button--secondary"
                disabled={!info}
                onClick={() => statePicker.current?.click()}
              >
                Load state
              </button>
              <input
                ref={statePicker}
                type="file"
                hidden
                onChange={(e) => {
                  const file = e.target.files?.[0];
                  e.target.value = "";
                  if (file) {
                    void file
                      .arrayBuffer()
                      .then((data) => onLoad(config, new Uint8Array(data)));
                  }
                }}
              />
              <button
                className="button button--sm button--secondary"
                disabled={!running || info?.remote}
                onClick={onExport}
              >
                Export state
              </button>
            </div>
            <p className={styles.hint}>
              The in-browser ledger lives only while{" "}
              {info?.shared ? "a tab that opened this page" : "this tab"} stays
              open: export its state to keep it.
            </p>
            <p className={styles.hint}>
              Restarting the node starts a new, empty ledger for{" "}
              {info?.shared
                ? "every tab of this site in this browser"
                : "this tab"}
              , and loading a state starts it from a ledger state file of the
              network set below, as exporting the state or{" "}
              <code>starstream ledger state export</code> writes. Its admin is
              the development admin key <code>starstream node</code> defaults
              to, which funds each new wallet and, when the ledger starts
              without a state, each wallet of a tab on it that has no account
              there. Pages of this site reach it at its URL while this tab is
              open.
            </p>
          </div>

          <details className={styles.advanced}>
            <summary>Advanced</summary>
            <div className={styles.grid}>
              <TextField
                label="Network"
                value={config.network}
                onChange={set("network")}
              />
              <TextField
                label="Fuel"
                value={config.fuel}
                onChange={set("fuel")}
              />
              <TextField
                label="Maximum requests"
                value={config.maxRequests}
                onChange={set("maxRequests")}
              />
              <TextField
                label="Cardano block height"
                value={config.cardanoBlockHeight}
                onChange={set("cardanoBlockHeight")}
              />
              <TextField
                label="Cardano current slot"
                value={config.cardanoCurrentSlot}
                onChange={set("cardanoCurrentSlot")}
              />
            </div>
          </details>
        </>
      )}

      <h4 className={styles.sectionTitle}>Connection</h4>
      <div className={styles.section}>
        <Copyable label="URL" value={running ? info?.url : undefined} />
        <Copyable label="Network" value={running ? info?.network : undefined} />
        {info?.adminPublicKey ? (
          <Copyable label="Admin key" value={info.adminPublicKey} />
        ) : null}
      </div>
    </div>
  );
}
