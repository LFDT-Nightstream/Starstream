#!/usr/bin/env bun
/**
 * Rapid differential triage harness for staged upstream `.wast` files.
 *
 * Runs `.wast` files through:
 *   1. `wasm-krs-compare wasmtime --serve wasmtime` (persistent serve process with auto-restart)
 *   2. `krs session --package wasm-krs --definition main` (persistent session pool with auto-restart,
 *      or one-shot `krs run` when `--no-session` is passed)
 *
 * Classifies each file into agreement / disagreement buckets to hunt for
 * operational semantics and concrete syntax disagreements in Wave 2A+.
 *
 * Usage:
 *   bun semantics/wasm-krs/scripts/triage-upstream.ts [options] [paths...]
 *
 * Options:
 *   --dir <dir>              Directory of `.wast` files (default: semantics/wasm-krs/kink/upstream)
 *   --wasmtime-only          Only run Wasmtime 51 (`wasm-krs-compare`), skip `krs`
 *   --krs-only               Only run `krs`, skip Wasmtime 51
 *   --compare-bin <path>     Path to `wasm-krs-compare` binary
 *   --krs-bin <path>         Path to `krs` binary (default: $KRS or /private/tmp/k-rust-327760732/target/release/krs)
 *   --krs-package <name>     KRS package name (default: wasm-krs)
 *   --krs-definition <name>  KRS definition/facet name (default: main)
 *   --no-session             Use one-shot `krs run` subprocesses instead of persistent `krs session` pool
 *   --jobs <n>               Max concurrent `krs` workers (default: 4)
 *   --timeout-ms <ms>        Per-file timeout for `krs` in ms (default: 60000)
 *   --limit <n>              Cap number of `.wast` files processed
 *   --only-disagreements     Print only disagreements / errors in text output
 *   --json                   Print full JSON report to stdout
 *   --out <file>             Write full JSON report to file
 *   -h, --help               Show help
 */

import { existsSync, readdirSync, statSync, writeFileSync } from "node:fs";
import { join, relative, resolve } from "node:path";

const SCRIPT_DIR = import.meta.dir;
export const WASM_KRS_DIR = resolve(SCRIPT_DIR, "..");
export const REPO_ROOT = resolve(WASM_KRS_DIR, "..", "..");
export const DEFAULT_UPSTREAM_DIR = join(WASM_KRS_DIR, "kink", "upstream");
export const DEFAULT_KRS_BIN = "/private/tmp/k-rust-327760732/target/release/krs";
export const DEFAULT_CARGO_TARGET_DIR = "/tmp/wasm-krs-target/target";

export type WasmtimeOutcome =
  | { kind: "final"; results: string; elapsedMs: number }
  | { kind: "refused"; message: string; elapsedMs: number }
  | { kind: "parse-rejected"; message: string; elapsedMs: number }
  | { kind: "error"; message: string; elapsedMs: number };

export type KrsOutcome =
  | { kind: "finished"; results: string | null; status: string | null; elapsedMs: number }
  | { kind: "refused"; reason: string; elapsedMs: number }
  | { kind: "parse-rejected"; message: string; elapsedMs: number }
  | { kind: "timeout"; elapsedMs: number }
  | { kind: "unavailable"; reason: string }
  | { kind: "error"; message: string; elapsedMs: number };

export type TriageBucket =
  | "agree-final"
  | "agree-refused"
  | "agree-parse-rejected"
  | "disagree-accept"
  | "disagree-results"
  | "krs-parse-error"
  | "krs-timeout"
  | "krs-error"
  | "wasmtime-only-ok"
  | "wasmtime-only-refused"
  | "wasmtime-only-parse-rejected"
  | "wasmtime-only-error"
  | "krs-only-finished"
  | "krs-only-refused"
  | "krs-only-parse-rejected"
  | "krs-only-error";

export interface TriageEntry {
  file: string;
  bucket: TriageBucket;
  wasmtime?: WasmtimeOutcome;
  krs?: KrsOutcome;
  detail?: string;
}

export interface TriageReport {
  total: number;
  counts: Record<string, number>;
  disagreements: TriageEntry[];
  entries: TriageEntry[];
}

export interface TriageOptions {
  files: string[];
  wasmtimeOnly?: boolean;
  krsOnly?: boolean;
  compareBin?: string;
  krsBin?: string;
  krsPackage?: string;
  krsDefinition?: string;
  useSession?: boolean;
  jobs?: number;
  timeoutMs?: number;
}

export function resolveKrsBin(explicit?: string): string {
  if (explicit) return explicit;
  if (Bun.env.KRS) return Bun.env.KRS;
  if (existsSync(DEFAULT_KRS_BIN)) return DEFAULT_KRS_BIN;
  return "krs";
}

export function buildKrsEnv(): Record<string, string | undefined> {
  return {
    ...process.env,
    CARGO_NET_OFFLINE: process.env.CARGO_NET_OFFLINE ?? "true",
    RUSTUP_TOOLCHAIN: process.env.RUSTUP_TOOLCHAIN ?? "1.99.1",
    CARGO_TARGET_DIR: process.env.CARGO_TARGET_DIR ?? DEFAULT_CARGO_TARGET_DIR,
  };
}

export function findCompareBin(explicit?: string): string {
  if (explicit) return resolve(explicit);
  const release = join(REPO_ROOT, "target", "release", "wasm-krs-compare");
  if (existsSync(release)) return release;
  const debug = join(REPO_ROOT, "target", "debug", "wasm-krs-compare");
  if (existsSync(debug)) return debug;
  throw new Error(
    "wasm-krs-compare binary not found in target/release or target/debug; run `cargo build -p wasm-krs-compare`",
  );
}

/**
 * Line-buffered reader over a subprocess stdout stream with optional timeout support.
 */
class LineReader {
  private reader: ReadableStreamDefaultReader<Uint8Array>;
  private decoder = new TextDecoder();
  private buffer = "";

  constructor(stream: ReadableStream<Uint8Array>) {
    this.reader = stream.getReader();
  }

  async readLine(timeoutMs?: number): Promise<{ line: string | null; timedOut: boolean }> {
    const readPromise = (async (): Promise<string | null> => {
      while (true) {
        const nl = this.buffer.indexOf("\n");
        if (nl !== -1) {
          const line = this.buffer.slice(0, nl).replace(/\r$/, "");
          this.buffer = this.buffer.slice(nl + 1);
          return line;
        }
        const { value, done } = await this.reader.read();
        if (done) {
          if (this.buffer.length > 0) {
            const rest = this.buffer;
            this.buffer = "";
            return rest;
          }
          return null;
        }
        this.buffer += this.decoder.decode(value, { stream: true });
      }
    })();

    if (timeoutMs === undefined || timeoutMs <= 0) {
      return { line: await readPromise, timedOut: false };
    }

    let timer: ReturnType<typeof setTimeout> | undefined;
    const timeoutPromise = new Promise<{ line: null; timedOut: true }>((resolveTimeout) => {
      timer = setTimeout(() => resolveTimeout({ line: null, timedOut: true }), timeoutMs);
    });
    const result = await Promise.race([
      readPromise.then((line) => ({ line, timedOut: false as const })),
      timeoutPromise,
    ]);
    if (timer !== undefined) clearTimeout(timer);
    return result;
  }

  release(): void {
    try {
      this.reader.releaseLock();
    } catch {
      // ignore
    }
  }
}

/**
 * Persistent client for `wasm-krs-compare wasmtime --serve wasmtime`
 * speaking `kink-adapter-serve/1` + `kink-implementation/6`.
 *
 * Automatically restarts the child process if a request crashes, closes, or
 * times out the server, so one bad file can never poison subsequent files.
 */
export class WasmtimeServeClient {
  private proc: Bun.Subprocess<"pipe", "pipe", "pipe"> | null = null;
  private reader: LineReader | null = null;
  private closed = true;
  private readonly compareBin: string;
  private readonly timeoutMs: number;
  public restarts = 0;

  private constructor(compareBin: string, timeoutMs: number) {
    this.compareBin = compareBin;
    this.timeoutMs = timeoutMs;
  }

  static async start(compareBin?: string, timeoutMs = 30_000): Promise<WasmtimeServeClient> {
    const bin = findCompareBin(compareBin);
    const client = new WasmtimeServeClient(bin, timeoutMs);
    await client.spawn();
    return client;
  }

  private async spawn(): Promise<void> {
    const proc = Bun.spawn([this.compareBin, "wasmtime", "--serve", "wasmtime"], {
      cwd: REPO_ROOT,
      stdin: "pipe",
      stdout: "pipe",
      stderr: "pipe",
    });
    const reader = new LineReader(proc.stdout);
    const { line, timedOut } = await reader.readLine(15_000);
    if (timedOut || line === null) {
      reader.release();
      try {
        proc.kill();
      } catch {
        // ignore
      }
      const stderr = timedOut ? "handshake timed out" : await new Response(proc.stderr).text();
      throw new Error(`wasm-krs-compare --serve exited before handshake: ${stderr.trim()}`);
    }
    const handshake = JSON.parse(line) as { serve?: string; leg?: string };
    if (handshake.serve !== "kink-adapter-serve/1") {
      reader.release();
      try {
        proc.kill();
      } catch {
        // ignore
      }
      throw new Error(`unexpected serve handshake: ${line}`);
    }
    this.proc = proc;
    this.reader = reader;
    this.closed = false;
  }

  private async killCurrent(): Promise<void> {
    this.closed = true;
    const proc = this.proc;
    const reader = this.reader;
    this.proc = null;
    this.reader = null;
    reader?.release();
    if (proc) {
      try {
        proc.stdin.end();
      } catch {
        // ignore
      }
      try {
        proc.kill();
      } catch {
        // ignore
      }
      try {
        await Promise.race([
          proc.exited,
          new Promise((r) => setTimeout(r, 1000)),
        ]);
      } catch {
        // ignore
      }
    }
  }

  private async ensureRunning(): Promise<void> {
    if (!this.closed && this.proc && this.reader) return;
    await this.killCurrent();
    this.restarts++;
    await this.spawn();
  }

  async runSource(source: string): Promise<WasmtimeOutcome> {
    const t0 = performance.now();
    try {
      await this.ensureRunning();
    } catch (e) {
      return {
        kind: "error",
        message: `failed to restart wasm-krs-compare --serve: ${String(e)}`,
        elapsedMs: Math.round(performance.now() - t0),
      };
    }

    const req = JSON.stringify({
      protocol: "kink-implementation/6",
      inputs: { pgm: { $text: source } },
    });

    try {
      this.proc!.stdin.write(req + "\n");
      await this.proc!.stdin.flush();
    } catch (e) {
      await this.killCurrent();
      return {
        kind: "error",
        message: `wasm-krs-compare --serve write failed (will auto-restart): ${String(e)}`,
        elapsedMs: Math.round(performance.now() - t0),
      };
    }

    const { line, timedOut } = await this.reader!.readLine(this.timeoutMs);
    const elapsedMs = Math.round(performance.now() - t0);
    if (timedOut) {
      await this.killCurrent();
      return {
        kind: "error",
        message: `wasm-krs-compare --serve timed out after ${elapsedMs}ms (will auto-restart)`,
        elapsedMs,
      };
    }
    if (line === null) {
      await this.killCurrent();
      return {
        kind: "error",
        message: "wasm-krs-compare --serve crashed/closed unexpectedly (will auto-restart)",
        elapsedMs,
      };
    }

    let parsed: { row?: { status: number; stdout: string; stderr: string } };
    try {
      parsed = JSON.parse(line);
    } catch (e) {
      return { kind: "error", message: `invalid JSON from serve: ${String(e)}`, elapsedMs };
    }
    if (!parsed.row) {
      return { kind: "error", message: `unexpected serve reply: ${line}`, elapsedMs };
    }
    if (parsed.row.status !== 0) {
      return {
        kind: "error",
        message: parsed.row.stderr || `non-zero row status ${parsed.row.status}`,
        elapsedMs,
      };
    }

    let answer: {
      end: string;
      cells?: Record<string, unknown>;
      message?: string;
      refused?: { end: string };
      reason?: string;
    };
    try {
      answer = parseRunnerJson(parsed.row.stdout);
    } catch (e) {
      return { kind: "error", message: `invalid answer JSON: ${String(e)}`, elapsedMs };
    }

    if (answer.end === "final") {
      const results = stringifyKrsCell(answer.cells?.results);
      if (results === null) return { kind: "error", message: "Missing Wasmtime results", elapsedMs };
      return { kind: "final", results, elapsedMs };
    }
    if (answer.end === "rejected") {
      if (answer.refused) {
        return { kind: "refused", message: answer.message ?? "refused", elapsedMs };
      }
      return { kind: "parse-rejected", message: answer.message ?? "parse error", elapsedMs };
    }
    return {
      kind: "error",
      message: `${answer.end}: ${answer.reason ?? answer.message ?? "unknown"}`,
      elapsedMs,
    };
  }

  async close(): Promise<void> {
    await this.killCurrent();
  }
}

/**
 * Persistent client for `krs session --package <pkg> --definition <def>`
 * speaking `krs-session/1`.
 *
 * Loads the compiled K definition once per worker and serves sequential `.wast`
 * runs over JSONL stdin/stdout, automatically restarting on timeout or crash.
 */
export class KrsSessionClient {
  private proc: Bun.Subprocess<"pipe", "pipe", "pipe"> | null = null;
  private reader: LineReader | null = null;
  private closed = true;
  private nextId = 1;
  private readonly krsBin: string;
  private readonly pkg: string;
  private readonly definition: string;
  private readonly startupTimeoutMs: number;

  private constructor(krsBin: string, pkg: string, definition: string, startupTimeoutMs: number) {
    this.krsBin = krsBin;
    this.pkg = pkg;
    this.definition = definition;
    this.startupTimeoutMs = startupTimeoutMs;
  }

  static async start(
    krsBin: string,
    pkg: string,
    definition: string,
    startupTimeoutMs = 180_000,
  ): Promise<KrsSessionClient> {
    const client = new KrsSessionClient(krsBin, pkg, definition, startupTimeoutMs);
    await client.spawn();
    return client;
  }

  private async spawn(): Promise<void> {
    const proc = Bun.spawn(
      [
        this.krsBin,
        "session",
        "--package",
        this.pkg,
        "--definition",
        this.definition,
      ],
      {
        cwd: WASM_KRS_DIR,
        env: buildKrsEnv(),
        stdin: "pipe",
        stdout: "pipe",
        stderr: "pipe",
      },
    );
    const reader = new LineReader(proc.stdout);

    // Send a lightweight ping (`clear_states`) so we wait for definition load
    // before timing actual `.wast` executions.
    const ping = JSON.stringify({ id: 0, op: "clear_states" });
    proc.stdin.write(ping + "\n");
    await proc.stdin.flush();

    const { line, timedOut } = await reader.readLine(this.startupTimeoutMs);
    if (timedOut || line === null) {
      reader.release();
      try {
        proc.kill();
      } catch {
        // ignore
      }
      const stderr = timedOut
        ? `krs session startup timed out after ${this.startupTimeoutMs}ms`
        : await new Response(proc.stderr).text();
      throw new Error(`krs session failed to start: ${stderr.trim()}`);
    }
    const resp = JSON.parse(line) as { schema?: string; ok?: boolean; error?: string };
    if (resp.schema !== "krs-session/1" || resp.ok !== true) {
      reader.release();
      try {
        proc.kill();
      } catch {
        // ignore
      }
      throw new Error(`unexpected krs session warmup response: ${line}`);
    }

    this.proc = proc;
    this.reader = reader;
    this.closed = false;
  }

  private async killCurrent(): Promise<void> {
    this.closed = true;
    const proc = this.proc;
    const reader = this.reader;
    this.proc = null;
    this.reader = null;
    reader?.release();
    if (proc) {
      try {
        proc.stdin.end();
      } catch {
        // ignore
      }
      try {
        proc.kill();
      } catch {
        // ignore
      }
      try {
        await Promise.race([
          proc.exited,
          new Promise((r) => setTimeout(r, 1000)),
        ]);
      } catch {
        // ignore
      }
    }
  }

  private async ensureRunning(): Promise<void> {
    if (!this.closed && this.proc && this.reader) return;
    await this.killCurrent();
    await this.spawn();
  }

  async runSource(source: string, timeoutMs: number): Promise<KrsOutcome> {
    try {
      await this.ensureRunning();
    } catch (e) {
      return { kind: "error", message: String(e), elapsedMs: 0 };
    }

    const t0 = performance.now();
    const id = this.nextId++;
    const req = JSON.stringify({
      id,
      op: "run",
      program: source,
      include_end: true,
    });

    try {
      this.proc!.stdin.write(req + "\n");
      await this.proc!.stdin.flush();
    } catch (e) {
      await this.killCurrent();
      return {
        kind: "error",
        message: `krs session write failed: ${String(e)}`,
        elapsedMs: Math.round(performance.now() - t0),
      };
    }

    const { line, timedOut } = await this.reader!.readLine(timeoutMs);
    const elapsedMs = Math.round(performance.now() - t0);
    if (timedOut) {
      await this.killCurrent();
      return { kind: "timeout", elapsedMs };
    }
    if (line === null) {
      await this.killCurrent();
      return {
        kind: "error",
        message: "krs session exited unexpectedly while running file",
        elapsedMs,
      };
    }

    let resp: {
      schema?: string;
      ok?: boolean;
      error?: string;
      halt?: string;
      end_error?: string;
      end?: {
        class?: string;
        reason?: string;
        cells?: Record<string, unknown>;
      };
    };
    try {
      resp = parseRunnerJson(line);
    } catch (e) {
      return {
        kind: "error",
        message: `invalid JSON from krs session (${String(e)}): ${line.slice(0, 400)}`,
        elapsedMs,
      };
    }

    if (resp.ok === false) {
      const msg = resp.error ?? "krs session returned ok=false";
      if (isSessionParseError(msg)) {
        return { kind: "parse-rejected", message: msg, elapsedMs };
      }
      return { kind: "error", message: msg.slice(0, 800), elapsedMs };
    }

    const end = resp.end;
    if (end?.class === "finished") {
      return {
        kind: "finished",
        results: stringifyKrsCell(end.cells?.results),
        status: stringifyKrsCell(end.cells?.status),
        elapsedMs,
      };
    }
    if (end?.class === "refused") {
      return {
        kind: "refused",
        reason: end.reason ?? stringifyKrsCell(end.cells?.status) ?? "refused",
        elapsedMs,
      };
    }

    return {
      kind: "error",
      message:
        resp.end_error ??
        `unexpected krs session end (halt=${String(resp.halt)}, end.class=${String(end?.class)}): ${line.slice(0, 400)}`,
      elapsedMs,
    };
  }

  async close(): Promise<void> {
    if (!this.closed && this.proc) {
      try {
        this.proc.stdin.write(JSON.stringify({ id: this.nextId++, op: "shutdown" }) + "\n");
        await this.proc.stdin.flush();
      } catch {
        // ignore
      }
    }
    await this.killCurrent();
  }
}

function isSessionParseError(msg: string): boolean {
  return (
    msg.includes("does not parse at sort") ||
    msg.includes("could not parse program") ||
    msg.includes("Scanner error:") ||
    msg.includes("Parse error:") ||
    msg.includes("krs::exec::parse")
  );
}

function checkKrsAvailable(krsBin: string): { ok: true } | { ok: false; reason: string } {
  try {
    const res = Bun.spawnSync([krsBin, "--help"], {
      env: buildKrsEnv(),
      stdout: "pipe",
      stderr: "pipe",
    });
    if (res.exitCode === 0) return { ok: true };
    return { ok: false, reason: `${krsBin} --help exited ${res.exitCode}` };
  } catch (e) {
    return { ok: false, reason: `${krsBin} not found: ${String(e)}` };
  }
}

function isKrsParseError(stderr: string): boolean {
  const lines = stderr.trim().split("\n").filter(Boolean);
  if (lines.length === 0) return false;
  try {
    const records = lines.map(
      (line) =>
        JSON.parse(line) as {
          schema_version?: number;
          severity?: string;
          code?: string;
        },
    );
    return records.some((r) => r?.code === "krs::exec::parse");
  } catch {
    return stderr.includes("krs::exec::parse") || isSessionParseError(stderr);
  }
}

// Runner protocols also encode wide integers as decimal strings or $int.
// Preserve the numeric token before conversion to an IEEE-754 number.
export function parseRunnerJson<T>(text: string): T {
  return JSON.parse(text, (_, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) && /^-?\d+$/.test(context.source)
      ? context.source
      : value);
}

function canonicalizeJson(val: unknown): unknown {
  if (Array.isArray(val)) {
    return val.map(canonicalizeJson);
  }
  if (val !== null && typeof val === "object") {
    const rec = val as Record<string, unknown>;
    const keys = Object.keys(rec);
    // Normalize `kink-implementation/6` tagged big-int `{"$int":"<digits>"}`
    // to match `krs-session/1` / `krs run --output end` string big-int `"<digits>"`.
    if (keys.length === 1 && keys[0] === "$int" && typeof rec["$int"] === "string") {
      return rec["$int"];
    }
    const out: Record<string, unknown> = {};
    for (const k of keys.sort()) {
      out[k] = canonicalizeJson(rec[k]);
    }
    return out;
  }
  return val;
}

/**
 * Convert a structured `krs --output end` / `krs-session/1` cell value to a
 * canonical comparable string.
 */
export function stringifyKrsCell(val: unknown): string | null {
  if (val === undefined || val === null) return null;
  if (typeof val === "string") return val;
  return JSON.stringify(canonicalizeJson(val));
}

async function runKrsFileOneShot(
  file: string,
  krsBin: string,
  pkg: string,
  definition: string,
  timeoutMs: number,
): Promise<KrsOutcome> {
  const t0 = performance.now();
  const proc = Bun.spawn(
    [
      krsBin,
      "run",
      "--package",
      pkg,
      "--definition",
      definition,
      "--output",
      "end",
      "--message-format",
      "json",
      resolve(file),
    ],
    {
      cwd: WASM_KRS_DIR,
      env: buildKrsEnv(),
      stdout: "pipe",
      stderr: "pipe",
    },
  );

  let timedOut = false;
  const timer = setTimeout(() => {
    timedOut = true;
    try {
      proc.kill();
    } catch {
      // ignore
    }
  }, timeoutMs);

  const [stdout, stderr, exitCode] = await Promise.all([
    new Response(proc.stdout).text(),
    new Response(proc.stderr).text(),
    proc.exited,
  ]);
  clearTimeout(timer);
  const elapsedMs = Math.round(performance.now() - t0);

  if (timedOut) {
    return { kind: "timeout", elapsedMs };
  }
  if (exitCode !== 0) {
    if (isKrsParseError(stderr)) {
      return { kind: "parse-rejected", message: stderr.trim(), elapsedMs };
    }
    return {
      kind: "error",
      message: (stderr.trim() || stdout.trim() || `krs exited with code ${exitCode}`).slice(0, 600),
      elapsedMs,
    };
  }

  try {
    const end = parseRunnerJson(stdout) as {
      class?: string;
      reason?: string;
      cells?: Record<string, unknown>;
    };
    if (end.class === "finished") {
      return {
        kind: "finished",
        results: stringifyKrsCell(end.cells?.results),
        status: stringifyKrsCell(end.cells?.status),
        elapsedMs,
      };
    }
    if (end.class === "refused") {
      return {
        kind: "refused",
        reason: end.reason ?? stringifyKrsCell(end.cells?.status) ?? "refused",
        elapsedMs,
      };
    }
    return {
      kind: "error",
      message: `unexpected krs end class "${String(end.class)}": ${stdout.slice(0, 400)}`,
      elapsedMs,
    };
  } catch (e) {
    return {
      kind: "error",
      message: `failed to parse krs end JSON (${String(e)}): ${stdout.slice(0, 400)}`,
      elapsedMs,
    };
  }
}

export function classify(
  file: string,
  wt?: WasmtimeOutcome,
  krs?: KrsOutcome,
): TriageEntry {
  const rel = relative(REPO_ROOT, resolve(file));

  if (krs?.kind === "unavailable") {
    return { file: rel, bucket: "krs-error", wasmtime: wt, krs, detail: krs.reason };
  }
  if (krs?.kind === "finished" && krs.results === null) {
    return { file: rel, bucket: "krs-error", wasmtime: wt, krs, detail: "Missing KRS results" };
  }
  if (wt && !krs) {
    const bucket: TriageBucket =
      wt.kind === "final"
        ? "wasmtime-only-ok"
        : wt.kind === "refused"
          ? "wasmtime-only-refused"
          : wt.kind === "parse-rejected"
            ? "wasmtime-only-parse-rejected"
            : "wasmtime-only-error";
    return {
      file: rel,
      bucket,
      wasmtime: wt,
      krs,
      detail: wt.kind === "final" ? undefined : wt.message,
    };
  }

  if (!wt && krs) {
    const bucket: TriageBucket =
      krs.kind === "finished"
        ? "krs-only-finished"
        : krs.kind === "refused"
          ? "krs-only-refused"
          : krs.kind === "parse-rejected"
            ? "krs-only-parse-rejected"
            : "krs-only-error";
    return { file: rel, bucket, krs, detail: krs.kind === "error" ? krs.message : undefined };
  }

  if (!wt || !krs) {
    return { file: rel, bucket: "krs-error", detail: "no runner executed" };
  }

  if (krs.kind === "timeout") {
    return { file: rel, bucket: "krs-timeout", wasmtime: wt, krs, detail: `krs timed out after ${krs.elapsedMs}ms` };
  }
  if (krs.kind === "error") {
    return { file: rel, bucket: "krs-error", wasmtime: wt, krs, detail: krs.message };
  }
  if (wt.kind === "error") {
    return { file: rel, bucket: "disagree-accept", wasmtime: wt, krs, detail: `wasmtime error: ${wt.message}` };
  }

  if (wt.kind === "parse-rejected" && krs.kind === "parse-rejected") {
    return { file: rel, bucket: "agree-parse-rejected", wasmtime: wt, krs };
  }
  if (wt.kind !== "parse-rejected" && krs.kind === "parse-rejected") {
    return {
      file: rel,
      bucket: "krs-parse-error",
      wasmtime: wt,
      krs,
      detail: `wasmtime=${wt.kind}, krs failed to parse: ${krs.message.slice(0, 300)}`,
    };
  }
  if (wt.kind === "refused" && krs.kind === "refused") {
    return { file: rel, bucket: "agree-refused", wasmtime: wt, krs };
  }
  if (wt.kind === "final" && krs.kind === "finished") {
    if (
      krs.results !== null &&
      wt.results !== krs.results
    ) {
      return {
        file: rel,
        bucket: "disagree-results",
        wasmtime: wt,
        krs,
        detail: `results differ:\n  wasmtime: ${wt.results.slice(0, 300)}\n  krs:      ${krs.results.slice(0, 300)}`,
      };
    }
    return { file: rel, bucket: "agree-final", wasmtime: wt, krs };
  }

  const extra =
    krs.kind === "refused"
      ? ` (krs reason: ${krs.reason})`
      : wt.kind === "refused" || wt.kind === "parse-rejected"
        ? ` (wt: ${wt.message.slice(0, 200)})`
        : "";
  return {
    file: rel,
    bucket: "disagree-accept",
    wasmtime: wt,
    krs,
    detail: `wasmtime=${wt.kind} vs krs=${krs.kind}${extra}`,
  };
}

export function collectWastFiles(paths: string[]): string[] {
  const out: string[] = [];
  const walk = (p: string) => {
    const abs = resolve(p);
    if (!existsSync(abs)) {
      throw new Error(`Path does not exist: ${p}`);
    }
    const st = statSync(abs);
    if (st.isFile()) {
      if (abs.endsWith(".wast") || abs.endsWith(".wat")) out.push(abs);
      return;
    }
    if (st.isDirectory()) {
      for (const entry of readdirSync(abs).sort()) {
        walk(join(abs, entry));
      }
    }
  };
  for (const p of paths) walk(p);
  return out;
}

export async function triageFiles(opts: TriageOptions): Promise<TriageReport> {
  const runWasmtime = !opts.krsOnly;
  const runKrs = !opts.wasmtimeOnly;
  const krsBin = resolveKrsBin(opts.krsBin);
  const krsPkg = opts.krsPackage ?? "wasm-krs";
  const krsDef = opts.krsDefinition ?? "main";
  const useSession = opts.useSession ?? true;
  const jobs = Math.max(1, opts.jobs ?? 4);
  const timeoutMs = opts.timeoutMs ?? 60_000;

  // Read all file sources once up front
  const fileSources = new Map<string, string>();
  for (const file of opts.files) {
    fileSources.set(file, await Bun.file(file).text());
  }

  let wtClient: WasmtimeServeClient | null = null;
  if (runWasmtime) {
    wtClient = await WasmtimeServeClient.start(opts.compareBin);
  }

  const krsAvail = runKrs ? checkKrsAvailable(krsBin) : { ok: false as const, reason: "skipped (--wasmtime-only)" };

  const wtResults = new Map<string, WasmtimeOutcome>();
  try {
    if (wtClient) {
      for (const file of opts.files) {
        wtResults.set(file, await wtClient.runSource(fileSources.get(file)!));
      }
    }
  } finally {
    if (wtClient) await wtClient.close();
  }

  const krsResults = new Map<string, KrsOutcome>();
  if (runKrs) {
    if (!krsAvail.ok) {
      for (const file of opts.files) {
        krsResults.set(file, { kind: "unavailable", reason: krsAvail.reason });
      }
    } else if (useSession) {
      const workerCount = Math.min(jobs, opts.files.length);
      let nextIdx = 0;
      const runWorker = async () => {
        const session = await KrsSessionClient.start(krsBin, krsPkg, krsDef);
        try {
          while (nextIdx < opts.files.length) {
            const idx = nextIdx++;
            const file = opts.files[idx]!;
            const outcome = await session.runSource(fileSources.get(file)!, timeoutMs);
            krsResults.set(file, outcome);
          }
        } finally {
          await session.close();
        }
      };
      await Promise.all(Array.from({ length: workerCount }, () => runWorker()));
    } else {
      let nextIdx = 0;
      const worker = async () => {
        while (nextIdx < opts.files.length) {
          const idx = nextIdx++;
          const file = opts.files[idx]!;
          const outcome = await runKrsFileOneShot(file, krsBin, krsPkg, krsDef, timeoutMs);
          krsResults.set(file, outcome);
        }
      };
      await Promise.all(Array.from({ length: Math.min(jobs, opts.files.length) }, () => worker()));
    }
  }

  const entries: TriageEntry[] = [];
  const counts: Record<string, number> = {};
  const disagreements: TriageEntry[] = [];

  for (const file of opts.files) {
    const entry = classify(file, wtResults.get(file), krsResults.get(file));
    entries.push(entry);
    counts[entry.bucket] = (counts[entry.bucket] ?? 0) + 1;
    if (
      entry.bucket === "disagree-accept" ||
      entry.bucket === "disagree-results" ||
      entry.bucket === "krs-parse-error" ||
      entry.bucket === "krs-timeout" ||
      entry.bucket === "krs-error" ||
      entry.bucket === "krs-only-error" ||
      entry.bucket === "wasmtime-only-refused" ||
      entry.bucket === "wasmtime-only-parse-rejected" ||
      entry.bucket === "wasmtime-only-error"
    ) {
      disagreements.push(entry);
    }
  }

  return {
    total: entries.length,
    counts,
    disagreements,
    entries,
  };
}

function printUsage(): void {
  console.log(`Usage: bun semantics/wasm-krs/scripts/triage-upstream.ts [options] [paths...]

Options:
  --dir <dir>              Directory of .wast files (default: semantics/wasm-krs/kink/upstream)
  --wasmtime-only          Only run Wasmtime 51 (wasm-krs-compare --serve), skip krs
  --krs-only               Only run krs, skip Wasmtime 51
  --compare-bin <path>     Path to wasm-krs-compare binary
  --krs-bin <path>         Path to krs binary (default: $KRS or ${DEFAULT_KRS_BIN})
  --krs-package <name>     KRS package name (default: wasm-krs)
  --krs-definition <name>  KRS definition/facet name (default: main)
  --no-session             Use one-shot krs run subprocesses instead of persistent krs session pool
  --jobs <n>               Max concurrent krs workers (default: 4)
  --timeout-ms <ms>        Per-file krs timeout in ms (default: 60000)
  --limit <n>              Cap number of .wast files processed
  --only-disagreements     Only print disagreements / errors in text output
  --json                   Output full JSON report to stdout
  --out <file>             Write JSON report to file
  -h, --help               Show this help`);
}

if (import.meta.main) {
  const argv = Bun.argv.slice(2);
  let dir = DEFAULT_UPSTREAM_DIR;
  let wasmtimeOnly = false;
  let krsOnly = false;
  let compareBin: string | undefined;
  let krsBin: string | undefined;
  let krsPackage = "wasm-krs";
  let krsDefinition = "main";
  let useSession = true;
  let jobs = 4;
  let timeoutMs = 60_000;
  let limit: number | undefined;
  let onlyDisagreements = false;
  let jsonOut = false;
  let outFile: string | undefined;
  const positional: string[] = [];

  for (let i = 0; i < argv.length; i++) {
    const arg = argv[i]!;
    if (arg === "-h" || arg === "--help") {
      printUsage();
      process.exit(0);
    } else if (arg === "--dir") {
      dir = argv[++i]!;
    } else if (arg === "--wasmtime-only") {
      wasmtimeOnly = true;
    } else if (arg === "--krs-only") {
      krsOnly = true;
    } else if (arg === "--compare-bin") {
      compareBin = argv[++i]!;
    } else if (arg === "--krs-bin") {
      krsBin = argv[++i]!;
    } else if (arg === "--krs-package") {
      krsPackage = argv[++i]!;
    } else if (arg === "--krs-definition") {
      krsDefinition = argv[++i]!;
    } else if (arg === "--no-session") {
      useSession = false;
    } else if (arg === "--jobs") {
      jobs = Number.parseInt(argv[++i]!, 10);
    } else if (arg === "--timeout-ms") {
      timeoutMs = Number.parseInt(argv[++i]!, 10);
    } else if (arg === "--limit") {
      limit = Number.parseInt(argv[++i]!, 10);
    } else if (arg === "--only-disagreements") {
      onlyDisagreements = true;
    } else if (arg === "--json") {
      jsonOut = true;
    } else if (arg === "--out") {
      outFile = argv[++i]!;
    } else if (arg.startsWith("-")) {
      console.error(`Unknown option: ${arg}`);
      process.exit(2);
    } else {
      positional.push(arg);
    }
  }

  const targets = positional.length > 0 ? positional : existsSync(dir) ? [dir] : [];
  let files = targets.length > 0 ? collectWastFiles(targets) : [];
  if (limit !== undefined && limit >= 0) {
    files = files.slice(0, limit);
  }

  if (files.length === 0) {
    console.log("No .wast/.wat files found to triage.");
    process.exit(0);
  }

  const report = await triageFiles({
    files,
    wasmtimeOnly,
    krsOnly,
    compareBin,
    krsBin,
    krsPackage,
    krsDefinition,
    useSession,
    jobs,
    timeoutMs,
  });

  if (outFile) {
    writeFileSync(resolve(outFile), JSON.stringify(report, null, 2) + "\n", "utf8");
  }

  if (jsonOut) {
    console.log(JSON.stringify(report, null, 2));
  } else {
    console.log(`Triaged ${report.total} file(s):`);
    for (const [bucket, count] of Object.entries(report.counts).sort()) {
      console.log(`  ${bucket.padEnd(28)} ${count}`);
    }
    const toPrint = onlyDisagreements ? report.disagreements : report.entries;
    if (toPrint.length > 0) {
      console.log("");
      for (const e of toPrint) {
        const wtMs = e.wasmtime ? `${e.wasmtime.elapsedMs}ms` : "-";
        const krsMs =
          e.krs && "elapsedMs" in e.krs
            ? `${e.krs.elapsedMs}ms`
            : e.krs?.kind === "unavailable"
              ? "n/a"
              : "-";
        console.log(`[${e.bucket}] ${e.file} (wt=${wtMs}, krs=${krsMs})`);
        if (e.detail) {
          console.log(`    ${e.detail.replace(/\n/g, "\n    ")}`);
        }
      }
    }
  }

  if (report.disagreements.length > 0) {
    process.exit(1);
  }
}
