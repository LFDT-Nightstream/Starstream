import { Glob } from "bun";
import { basename, join } from "node:path";
import { packageDirectory, parseExactJson } from "../../krs-run";

const protocol = "kink-implementation/6";
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");

type CallExportAction = { CallExport: { name: string; arguments: unknown[] } };
type CallScriptAction = { CallScript: { name: string; arguments: unknown[] } };
type RunTestAction = { RunTest: { module: string; index: number } };
type Invocation = CallExportAction | CallScriptAction | RunTestAction;

const TYPE_MAP: Record<string, string> = {
  i8: "I8",
  i16: "I16",
  i32: "I32",
  i64: "I64",
  u8: "U8",
  u16: "U16",
  u32: "U32",
  u64: "U64",
  bool: "Bool",
};

function exactJsonValue(value: unknown): unknown {
  if (typeof value === "bigint") return JSON.rawJSON(value.toString());
  if (JSON.isRawJSON(value)) return value;
  if (Array.isArray(value)) return value.map(exactJsonValue);
  if (typeof value === "object" && value !== null) {
    if ("$int" in value && typeof (value as { $int: unknown }).$int === "string") {
      return JSON.rawJSON((value as { $int: string }).$int);
    }
    const out: Record<string, unknown> = {};
    for (const [k, v] of Object.entries(value)) {
      out[k] = exactJsonValue(v);
    }
    return out;
  }
  return value;
}

type DecodedValue = { ty: unknown; value: unknown };

function splitTopLevelCommas(input: string): string[] {
  if (input === "") return [];
  const parts: string[] = [];
  let depth = 0;
  let start = 0;
  for (let i = 0; i < input.length; i += 1) {
    const ch = input[i];
    if (ch === "[") depth += 1;
    else if (ch === "]") depth -= 1;
    else if (ch === "," && depth === 0) {
      parts.push(input.slice(start, i));
      start = i + 1;
    }
  }
  parts.push(input.slice(start));
  return parts;
}

function tupleTypeMembers(types: unknown[]): unknown {
  let acc: unknown = "End";
  for (let i = types.length - 1; i >= 0; i -= 1) {
    acc = { More: { head: types[i], rest: acc } };
  }
  return acc;
}

function decodeReading(reading: string): DecodedValue | null {
  if (reading === "unit") {
    return { ty: "Unit", value: "Unit" };
  }
  if (reading.startsWith("tuple:[") && reading.endsWith("]")) {
    const inner = reading.slice("tuple:[".length, -1);
    const items = splitTopLevelCommas(inner);
    const decoded: DecodedValue[] = [];
    for (const item of items) {
      const parsed = decodeReading(item);
      if (!parsed) return null;
      decoded.push(parsed);
    }
    return {
      ty: { Tuple: { members: tupleTypeMembers(decoded.map((d) => d.ty)) } },
      value: { Tuple: { members: decoded.map((d) => d.value) } },
    };
  }
  const match = /^(i8|i16|i32|i64|u8|u16|u32|u64|bool):(.+)$/.exec(reading);
  if (!match) return null;
  const [, rawTy, rawVal] = match;
  const ty = TYPE_MAP[rawTy];
  const value = rawTy === "bool" ? rawVal === "true" : JSON.rawJSON(rawVal);
  return { ty, value };
}

let cachedFixtures: string[] | null = null;
const fixtureTextCache = new Map<string, string>();

async function allFixtures(): Promise<string[]> {
  if (cachedFixtures !== null) return cachedFixtures;
  const list: string[] = [];
  for await (const rel of new Glob("fixtures/**/*.star").scan(import.meta.dir)) {
    list.push(join(import.meta.dir, rel));
  }
  const upstreamInputs = join(import.meta.dir, "../../../../starstream-to-wasm/tests/inputs");
  for await (const rel of new Glob("*.star").scan(upstreamInputs)) {
    list.push(join(upstreamInputs, rel));
  }
  list.sort();
  cachedFixtures = list;
  return list;
}

async function readFixtureText(path: string): Promise<string> {
  const cached = fixtureTextCache.get(path);
  if (cached !== undefined) return cached;
  const text = await Bun.file(path).text();
  fixtureTextCache.set(path, text);
  return text;
}

async function resolveFixture(entry: string, exportNames: string[], minTests: number): Promise<string | null> {
  const target = basename(entry);
  const fixtures = await allFixtures();
  const exact = fixtures.filter((full) => basename(full) === target);
  const suffixed = fixtures.filter((full) => basename(full) !== target && basename(full).endsWith(`-${target}`));
  const candidates = [...exact, ...suffixed];
  for (const candidate of candidates) {
    const text = await readFixtureText(candidate);
    const matchesExports = exportNames.every((name) => new RegExp(`\\bfn\\s+${name}\\b`).test(text));
    const testCount = (text.match(/\btest\b/g) ?? []).length;
    if (matchesExports && testCount >= minTests) {
      return candidate;
    }
  }
  return exact[0] ?? null;
}

function oracleInputs(sourceHex: string, invocations: Invocation[], checkOverflows: boolean) {
  const actions = invocations.map((action) => {
    if ("CallExport" in action) {
      return {
        CallScript: {
          name: action.CallExport.name,
          arguments: action.CallExport.arguments.map(exactJsonValue),
        },
      };
    }
    if ("CallScript" in action) {
      return {
        CallScript: {
          name: action.CallScript.name,
          arguments: action.CallScript.arguments.map(exactJsonValue),
        },
      };
    }
    return { RunTest: { index: action.RunTest.index } };
  });
  return {
    protocol,
    inputs: {
      source: { $hex: sourceHex },
      check_overflows: checkOverflows,
      report_trap_kind: true,
      actions,
    },
  };
}

type OracleResponse = {
  end: string;
  reason?: string;
  cells?: { outcome: string; observations: string[]; trap_kind?: string };
};

async function invokeOracleOneShot(payload: unknown): Promise<OracleResponse> {
  const native = Bun.spawnSync([oracle], {
    stdin: Buffer.from(JSON.stringify(payload)),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (native.exitCode !== 0) {
    throw new Error(native.stderr.toString().trim());
  }
  return parseExactJson(native.stdout.toString()) as OracleResponse;
}

class OracleServer {
  private proc: ReturnType<typeof Bun.spawn>;
  private reader: ReadableStreamDefaultReader<Uint8Array>;
  private buffer = "";
  private decoder = new TextDecoder();

  private constructor(proc: ReturnType<typeof Bun.spawn>) {
    this.proc = proc;
    this.reader = (proc.stdout as ReadableStream<Uint8Array>).getReader();
  }

  static async start(): Promise<OracleServer> {
    const proc = Bun.spawn([oracle, "--serve", "interpret-wasmtime"], {
      stdin: "pipe",
      stdout: "pipe",
      stderr: "inherit",
    });
    const server = new OracleServer(proc);
    try {
      const line = await server.readLine();
      const handshake = line && JSON.parse(line);
      if (handshake?.serve !== "kink-adapter-serve/1" || handshake.leg !== "interpret-wasmtime") {
        throw new Error(`Unexpected oracle serve handshake: ${line}`);
      }
      return server;
    } catch (error) {
      proc.kill();
      await proc.exited;
      throw error;
    }
  }

  private async readLine(): Promise<string | null> {
    while (true) {
      const nl = this.buffer.indexOf("\n");
      if (nl !== -1) {
        const line = this.buffer.slice(0, nl);
        this.buffer = this.buffer.slice(nl + 1);
        return line;
      }
      const { value, done } = await this.reader.read();
      if (done) return this.buffer.length > 0 ? this.buffer : null;
      this.buffer += this.decoder.decode(value, { stream: true });
    }
  }

  async close() {
    await (this.proc.stdin as Bun.FileSink).end();
    const status = await this.proc.exited;
    if (status !== 0) throw new Error(`Native observer exited with status ${status}`);
  }

  async ask(payload: unknown): Promise<OracleResponse> {
    const stdin = this.proc.stdin as Bun.FileSink;
    stdin.write(`${JSON.stringify(payload)}\n`);
    await stdin.flush();
    const line = await this.readLine();
    if (!line) throw new Error("Oracle server closed stdout unexpectedly");
    const wrapped = parseExactJson(line) as { row: { status: number; stdout: string; stderr: string } };
    if (wrapped.row.status !== 0) {
      throw new Error(wrapped.row.stderr || `Oracle server exited with status ${wrapped.row.status}`);
    }
    return parseExactJson(wrapped.row.stdout) as OracleResponse;
  }
}

// Unreachable does not identify a source-level cause. Re-run the very
// same source and action sequence in a fresh store with wrapping arithmetic.
// A trap that persists is left unclassified.
async function trapCause(
  kind: string | undefined,
  checked: boolean,
  wrappingControl: () => Promise<OracleResponse>,
): Promise<string> {
  if (!kind) throw new Error("Native trap has no observed cause");
  if (kind !== "wasm-unreachable" || !checked) return kind;
  const control = await wrappingControl();
  return control.end === "final" && control.cells?.outcome === "completed" ? "integer-trap" : kind;
}

export async function handleRequest(raw: string, askOracle: (payload: unknown) => Promise<OracleResponse>): Promise<string> {
  const request = parseExactJson(raw) as {
    protocol: string;
    inputs: {
      entry?: string;
      invocations?: Invocation[];
      check_overflows?: boolean;
      hydrated_inputs?: unknown[];
      host_replies?: unknown[];
      token_inputs?: unknown[];
    };
  };
  if (request.protocol !== protocol) {
    throw new Error("Unsupported KINK implementation protocol");
  }

  const { entry, invocations, check_overflows, hydrated_inputs, host_replies, token_inputs } = request.inputs;
  const isSupportedAction = (a: unknown): a is Invocation =>
    typeof a === "object" && a !== null && ("CallExport" in a || "CallScript" in a || "RunTest" in a);

  if (
    !Array.isArray(invocations) ||
    invocations.length === 0 ||
    !invocations.every(isSupportedAction) ||
    (Array.isArray(hydrated_inputs) && hydrated_inputs.length > 0) ||
    (Array.isArray(host_replies) && host_replies.length > 0) ||
    (Array.isArray(token_inputs) && token_inputs.length > 0)
  ) {
    return JSON.stringify({
      end: "could-not-apply",
      reason: "only single-module CallExport/CallScript/RunTest cases without hydrated/host/token inputs are compared",
      readings: [],
    });
  }

  const targetEntry = entry || (
    "RunTest" in invocations[0] ? invocations[0].RunTest.module : ""
  );
  if (!targetEntry) {
    return JSON.stringify({
      end: "could-not-apply",
      reason: "no ENTRY or RunTest module name provided",
      readings: [],
    });
  }

  const exportNames = invocations.flatMap((a) =>
    "CallExport" in a ? [a.CallExport.name] : "CallScript" in a ? [a.CallScript.name] : [],
  );
  const minTests = invocations.reduce(
    (max, a) => ("RunTest" in a ? Math.max(max, a.RunTest.index + 1) : max),
    0,
  );
  const fixturePath = await resolveFixture(targetEntry, exportNames, minTests);
  if (!fixturePath) {
    return JSON.stringify({
      end: "could-not-apply",
      reason: `no source fixture found for ${targetEntry}`,
      readings: [],
    });
  }

  const sourceHex = Buffer.from(await Bun.file(fixturePath).arrayBuffer()).toString("hex");
  const observed = await askOracle(oracleInputs(sourceHex, invocations, check_overflows ?? true));

  if (observed.end !== "final" || !observed.cells) {
    return JSON.stringify({
      end: "could-not-apply",
      reason: observed.reason ?? `native oracle returned ${observed.end}`,
      readings: [],
    });
  }

  const isCallScript = invocations.every((a) => "CallScript" in a);
  const isRunTest = invocations.every((a) => "RunTest" in a);

  if (observed.cells.outcome === "trap") {
    const kind = await trapCause(observed.cells.trap_kind, check_overflows ?? true,
      () => askOracle(oracleInputs(sourceHex, invocations, false)));
    return JSON.stringify({
      end: "final",
      cells: {
        outcome: "trap",
        guest_outcome: { Trapped: { kind } },
        observations: observed.cells.observations,
      },
      readings: [],
    });
  }

  if (observed.cells.outcome !== "completed") {
    throw new Error(`Unexpected native outcome: ${JSON.stringify(observed)}`);
  }

  if (isCallScript) {
    return JSON.stringify({
      end: "final",
      cells: {
        outcome: "completed",
        guest_outcome: "Pending",
        observations: observed.cells.observations,
      },
      readings: [],
    });
  }

  if (isRunTest) {
    return JSON.stringify({
      end: "final",
      cells: {
        outcome: "completed",
        guest_outcome: { Returned: { ty: "Unit", value: "Unit", resources: {} } },
        observations: [],
      },
      readings: [],
    });
  }

  const scriptReadings = observed.cells.observations.filter((item) => item.startsWith("script:"));
  const last = scriptReadings.at(-1);
  if (!last) {
    throw new Error(`Expected script reading in ${JSON.stringify(observed.cells.observations)}`);
  }
  const secondColon = last.indexOf(":", "script:".length);
  if (secondColon === -1) {
    throw new Error(`Unexpected script reading format: ${last}`);
  }
  const decoded = decodeReading(last.slice(secondColon + 1));
  if (!decoded) {
    return JSON.stringify({
      end: "could-not-apply",
      reason: `unsupported native reading format: ${last}`,
      readings: [],
    });
  }

  return JSON.stringify({
    end: "final",
    cells: {
      outcome: "completed",
      guest_outcome: { Returned: { ty: decoded.ty, value: decoded.value, resources: {} } },
      observations: [],
    },
    readings: [],
  });
}

if (import.meta.main && Bun.argv[2] === "--serve") {
  const leg = Bun.argv[3];
  if (!leg) throw new Error("missing leg after --serve");
  const server = await OracleServer.start();
  try {
    await serveRequests(server, leg);
  } finally {
    await server.close();
  }
} else if (import.meta.main) {
  const stdout = await handleRequest(await Bun.stdin.text(), invokeOracleOneShot);
  console.log(stdout);
}

async function serveRequests(server: OracleServer, leg: string) {
  process.stdout.write(`${JSON.stringify({ serve: "kink-adapter-serve/1", leg })}\n`);
  const reader = Bun.stdin.stream().getReader();
  const decoder = new TextDecoder();
  let buffer = "";
  while (true) {
    const { value, done } = await reader.read();
    if (done) break;
    buffer += decoder.decode(value, { stream: true });
    while (true) {
      const nl = buffer.indexOf("\n");
      if (nl === -1) break;
      const line = buffer.slice(0, nl);
      buffer = buffer.slice(nl + 1);
      if (line.trim() === "") continue;
      try {
        const stdout = await handleRequest(line, (p) => server.ask(p));
        process.stdout.write(`${JSON.stringify({ row: { status: 0, stdout, stderr: "" } })}\n`);
      } catch (err) {
        const stderr = err instanceof Error ? err.message : String(err);
        process.stdout.write(`${JSON.stringify({ row: { status: 1, stdout: "", stderr } })}\n`);
      }
    }
  }
}
