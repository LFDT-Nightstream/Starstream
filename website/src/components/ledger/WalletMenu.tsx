import { useEffect, useRef, useState } from "react";
import type { AccountInfo } from "../../ledger-explorer";
import { amount, color, key, walletName } from "./format";
import styles from "./styles.module.css";

/** Balance of `k`, or why it is unknown. */
function Balance({
  k,
  accounts,
}: {
  k: string;
  accounts: AccountInfo[] | undefined;
}) {
  const account = accounts?.find(({ key }) => key === k);
  if (account) {
    return (
      <span className={styles.walletBalance}>{amount(account.balance)}</span>
    );
  }
  const [text, title] = !accounts
    ? ["—", "The balance is unknown while the ledger is not running"]
    : ["no account", "This key has no account on this ledger"];
  return (
    <span className={styles.walletUnknown} title={title}>
      {text}
    </span>
  );
}

/**
 * Wallets of the tab, the active one of which signs what the page publishes
 * and runs.
 */
export function WalletMenu({
  wallets,
  wallet,
  accounts,
  remote,
  running,
  funding,
  onNew,
  onImport,
  onUse,
  onExport,
  onShow,
}: {
  /** Hex-encoded public keys of the wallets. */
  wallets: string[];
  /** Hex-encoded public key of the active wallet. */
  wallet: string | undefined;
  /** Accounts of the ledger, if known. */
  accounts: AccountInfo[] | undefined;
  remote: boolean;
  running: boolean;
  funding: boolean;
  onNew(): void;
  onImport(): void;
  onUse(key: string): void;
  onExport(key: string): void;
  onShow(key: string): void;
}) {
  const [open, setOpen] = useState(false);
  const [copied, setCopied] = useState<string>();
  const root = useRef<HTMLDivElement>(null);
  const trigger = useRef<HTMLButtonElement>(null);

  useEffect(() => {
    if (!open) {
      return;
    }
    const onPointerDown = (e: PointerEvent) => {
      if (!root.current?.contains(e.target as Node)) {
        setOpen(false);
      }
    };
    const onKeyDown = (e: KeyboardEvent) => {
      if (e.key === "Escape") {
        setOpen(false);
        trigger.current?.focus();
      }
    };
    document.addEventListener("pointerdown", onPointerDown);
    document.addEventListener("keydown", onKeyDown);
    return () => {
      document.removeEventListener("pointerdown", onPointerDown);
      document.removeEventListener("keydown", onKeyDown);
    };
  }, [open]);

  useEffect(() => {
    if (copied === undefined) {
      return;
    }
    const timer = setTimeout(() => setCopied(undefined), 1200);
    return () => clearTimeout(timer);
  }, [copied]);

  const account = (k: string) => accounts?.find(({ key }) => key === k);
  const name = (k: string) => walletName(wallets, k);
  const close = (f: () => void) => () => {
    setOpen(false);
    f();
  };

  return (
    <div className={styles.wallets} ref={root}>
      <button
        ref={trigger}
        className={styles.walletButton}
        aria-haspopup="dialog"
        aria-expanded={open}
        title={
          wallet
            ? `${name(wallet)} (${wallet}) signs what this page publishes and runs`
            : "Add a wallet to publish contracts and run scripts"
        }
        onClick={() => setOpen((open) => !open)}
      >
        {wallet ? (
          <>
            <span
              className={styles.walletDot}
              style={{ background: color(wallet) }}
            />
            <span className={styles.walletName}>{name(wallet)}</span>
            <code className={styles.walletKey}>{key(wallet)}</code>
            {accounts ? <Balance k={wallet} accounts={accounts} /> : null}
          </>
        ) : (
          <span className={styles.walletName}>
            {remote ? "Import wallet" : "Add wallet"}
          </span>
        )}
        <span className={styles.walletCaret} aria-hidden>
          ▾
        </span>
      </button>
      {open ? (
        <div
          className={styles.walletMenu}
          role="dialog"
          aria-label="Wallets of this tab"
        >
          <div className={styles.walletMenuTitle}>Wallets of this tab</div>
          {wallets.length ? (
            <ul className={styles.walletList}>
              {wallets.map((k) => (
                <li
                  key={k}
                  className={
                    k === wallet ? styles.walletRowActive : styles.walletRow
                  }
                >
                  <button
                    className={styles.walletSelect}
                    aria-pressed={k === wallet}
                    title={
                      k === wallet
                        ? "This wallet signs what this page publishes and runs"
                        : "Sign what this page publishes and runs with this wallet"
                    }
                    onClick={close(() => onUse(k))}
                  >
                    <span
                      className={styles.walletDot}
                      style={{ background: color(k) }}
                    />
                    <span className={styles.walletName}>{name(k)}</span>
                    {k === wallet ? (
                      <span className={styles.walletActive}>active</span>
                    ) : null}
                    <Balance k={k} accounts={accounts} />
                  </button>
                  <div className={styles.walletActions}>
                    <code className={styles.walletKey} title={k}>
                      {key(k)}
                    </code>
                    <button
                      className={styles.walletAction}
                      onClick={() => {
                        void navigator.clipboard?.writeText(k).then(
                          () => setCopied(k),
                          () => undefined,
                        );
                      }}
                    >
                      {copied === k ? "Copied" : "Copy key"}
                    </button>
                    <button
                      className={styles.walletAction}
                      disabled={!account(k)}
                      onClick={close(() => onShow(k))}
                    >
                      Account
                    </button>
                    <button
                      className={styles.walletAction}
                      title={`Download the secret key of this wallet, which "Import wallet key" accepts`}
                      onClick={close(() => onExport(k))}
                    >
                      Export key
                    </button>
                  </div>
                </li>
              ))}
            </ul>
          ) : (
            <p className={styles.walletEmpty}>
              No wallets in this tab yet. They live in this tab's memory only:
              export a key to keep it.
            </p>
          )}
          <div className={styles.walletMenuActions}>
            {remote ? null : (
              <button
                className="button button--sm button--primary"
                disabled={!running || funding}
                title="Generate a wallet, which the ledger admin funds"
                onClick={onNew}
              >
                {funding ? "Funding…" : "New wallet"}
              </button>
            )}
            <button
              className="button button--sm button--secondary"
              title={
                remote
                  ? "Use the secret key of a funded account of the remote ledger"
                  : "Use the secret key of an account of the ledger"
              }
              onClick={close(onImport)}
            >
              Import wallet key
            </button>
          </div>
        </div>
      ) : null}
    </div>
  );
}
