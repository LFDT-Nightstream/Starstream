import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

type ItfInt = { "#bigint": string };
type ItfIndex<T extends string> = { tag: T; value: ItfInt };
type ItfMap<K, V> = { "#map": [K, V][] };
type State = {
  tx_phase: { tag: "Loading" | "Running" | "Finished" };
  call_stack: unknown[];
  abi_read_remaining: ItfInt;
  output_cursor: ItfInt;
  next_utxo_id: ItfInt;
  next_token_id: ItfInt;
  token_interfaces: ItfMap<ItfIndex<"Token">, ItfInt>;
  token_owners: ItfMap<ItfIndex<"Token">, ItfIndex<"Utxo">>;
  output_tokens: { token: ItfInt; owner: ItfInt; storage: ItfInt[] }[];
};
type Trace = { states: { state?: State }[] };
type Request = { protocol: string; inputs?: { step?: unknown } };
type QuintExpr =
  | { kind: "int"; value: number }
  | { kind: "str"; value: string }
  | { kind: "name"; name: string }
  | { kind: "app"; opcode: string; args: QuintExpr[] };
type QuintParse = { modules: { name: string; declarations: { name: string; expr: QuintExpr }[] }[] };

const spec = join(import.meta.dir, "../../../../../starstream-interleaving-spec");
const quint = join(spec, "node_modules/.bin/quint");
const attached = "test_token_getter_finalizes_attached_token";
type Rejection = { selector: string; changed?: keyof State };
const originalRejections: Rejection[] = [
  { selector: "test_token_getter_rejects_missing_owner", changed: "token_owners" },
  { selector: "test_token_getter_rejects_wrong_owner", changed: "output_tokens" },
  { selector: "test_token_getter_rejects_wrong_interface" },
  { selector: "test_token_getter_rejects_wrong_storage" },
];
const guardRejections: Rejection[] = [
  { selector: "test_token_getter_guard_loading", changed: "tx_phase" },
  { selector: "test_token_getter_guard_finished", changed: "tx_phase" },
  { selector: "test_token_getter_guard_cursor_before_token_outputs", changed: "output_cursor" },
  { selector: "test_token_getter_guard_missing_output_row", changed: "output_tokens" },
  { selector: "test_token_getter_guard_unallocated_token", changed: "next_token_id" },
  { selector: "test_token_getter_guard_wrong_output_index", changed: "output_tokens" },
  { selector: "test_token_getter_guard_short_storage", changed: "output_tokens" },
];

const integer = (word: ItfInt) => BigInt(word["#bigint"]);
const term = (word: ItfInt) => ({ $int: integer(word).toString() });

function index<T extends string>(resource: ItfIndex<T>, kind: T) {
  if (resource.tag !== kind) throw new Error(`Expected ${kind}, observed ${resource.tag}`);
  return term(resource.value);
}

function project(state: State, interfaceId: ItfInt, storage: ItfInt[]) {
  return { GetTokenStorage: {
    checkpoint: { Before: {
      phase: state.tx_phase.tag,
      call_stack_empty: state.call_stack.length === 0,
      abi_read_remaining: term(state.abi_read_remaining),
      output_cursor: term(state.output_cursor),
      next_utxo_id: term(state.next_utxo_id),
      next_token_id: term(state.next_token_id),
      interfaces: { $map: state.token_interfaces["#map"].map(([token, id]) => [index(token, "Token"), term(id)]) },
      owners: { $map: state.token_owners["#map"].map(([token, utxo]) => [index(token, "Token"), index(utxo, "Utxo")]) },
      outputs: state.output_tokens.map(({ token, owner, storage }) => ({ Token: {
        token: term(token), owner: term(owner), storage: storage.map(term),
      } })),
    } },
    interface: term(interfaceId),
    storage: storage.map(term),
  } };
}

function wireProgram(program: ReturnType<typeof project>) {
  // KINK gives the peer decoded configuration input. This case uses small integer values
  // and integer-keyed maps, which KINK presents as JSON numbers and objects.
  return JSON.parse(JSON.stringify(program, (_key, value) => {
    if (typeof value?.$int === "string") {
      const decoded = Number(value.$int);
      if (!Number.isSafeInteger(decoded)) throw new Error("Expected a safe integer in the pinned getter cohort");
      return decoded;
    }
    if (Array.isArray(value?.$map)) {
      return Object.fromEntries(value.$map.map(([key, entry]) => [key.$int, entry]));
    }
    return value;
  }));
}

function runQuint(args: string[]) {
  const run = Bun.spawnSync([quint, ...args], { cwd: spec, stdout: "pipe", stderr: "pipe" });
  if (run.exitCode !== 0) throw new Error(`${run.stdout.toString()}\n${run.stderr.toString()}`);
}

function getterCalls(expr: QuintExpr): QuintExpr[][] {
  if (expr.kind !== "app") return [];
  if (expr.opcode === "get_token_storage") return [expr.args];
  return expr.args.flatMap(getterCalls);
}

function getterInput(parsed: QuintParse, main: string, selector: string) {
  const expression = (module: string, name: string) => parsed.modules.find(item => item.name === module)
    ?.declarations.find(item => item.name === name)?.expr;
  const run = expression(main, selector);
  const calls = run ? getterCalls(run) : [];
  const [interfaceId, payload] = calls[0] ?? [];
  if (calls.length !== 1 || interfaceId?.kind !== "int" || payload?.kind !== "app" || payload.opcode !== "Rec"
      || payload.args.length !== 2 || payload.args[0].kind !== "str" || payload.args[0].value !== "value") {
    throw new Error(`Expected a single literal token getter input in ${selector}`);
  }
  const input = payload.args[1];
  const words = input.kind === "name" && input.name === "UNIT_VALUE" ? expression("starstream", input.name) : input;
  if (words?.kind !== "app" || words.opcode !== "List") throw new Error(`Expected storage words in ${selector}`);
  const literal = (expr: QuintExpr): ItfInt => {
    if (expr.kind !== "int" || !Number.isSafeInteger(expr.value)) throw new Error(`Expected an exact integer literal in ${selector}`);
    return { "#bigint": expr.value.toString() };
  };
  return [literal(interfaceId), words.args.map(literal)] as const;
}

async function observe(guards: boolean) {
  const source = guards ? join(import.meta.dir, "guard-controls.qnt") : "spec/test.qnt";
  const main = guards ? "guard_controls" : "replay_trace";
  const prefix = guards ? "token_getter_guard_checkpoint" : "before_token_getter";
  const rejections = guards ? guardRejections : originalRejections;
  const directory = await mkdtemp(join(tmpdir(), "starstream-token-getter-"));
  try {
    const parsedFile = join(directory, "spec.json");
    runQuint(["parse", source, "--out", parsedFile]);
    const parsed = await Bun.file(parsedFile).json() as QuintParse;
    const selectors = [prefix, ...(guards ? [] : [attached]), ...rejections.map(({ selector }) => selector)];
    runQuint(["test", source, "--main", main, "--match", `^(${selectors.join("|")})$`,
      "--backend=typescript", `--out-itf=${join(directory, "{test}_{seq}.json")}`]);
    const trace = async (test: string): Promise<Trace> => {
      const matches = [...new Bun.Glob(`${test}_*.json`).scanSync(directory)];
      if (matches.length !== 1) throw new Error(`Expected one native trace for ${test}`);
      return await Bun.file(join(directory, matches[0])).json();
    };
    const [prior, ...runs] = await Promise.all(selectors.map(trace));
    const step = prior.states.length;
    const before = prior.states.at(-1)?.state;
    if (!before || !runs.every(run => Bun.deepEquals(prior.states, run.states.slice(0, step)))) {
      throw new Error("Native getter tests must share the exact checkpoint prefix");
    }
    const rejectedCases = rejections.map(({ selector, changed }, index) => {
      const run = runs[index + (guards ? 0 : 1)];
      const getter = changed ? step + 1 : step;
      const checkpoint = changed ? run.states[step]?.state : before;
      if (!checkpoint || run.states.length !== getter + 1 || run.states[getter].state !== undefined) {
        throw new Error(`Expected no getter successor in ${selector}`);
      }
      if (changed && (Bun.deepEquals(before[changed], checkpoint[changed])
          || !Bun.deepEquals(checkpoint, { ...before, [changed]: checkpoint[changed] }))) {
        throw new Error(`Expected only ${changed} to change in ${selector}`);
      }
      if (changed === "token_owners" && checkpoint.token_owners["#map"].length !== 0) {
        throw new Error(`Expected an empty owner map in ${selector}`);
      }
      return { selector, program: project(checkpoint, ...getterInput(parsed, main, selector)), result: "Disabled" };
    });
    if (guards) return rejectedCases;
    const after = runs[0].states[step]?.state;
    if (!after || integer(after.output_cursor) !== integer(before.output_cursor) + 1n
        || !Bun.deepEquals(after, { ...before, output_cursor: after.output_cursor })) {
      throw new Error("Native positive getter must only advance the output cursor");
    }
    return [
      { selector: attached, program: project(before, ...getterInput(parsed, main, attached)),
        result: { Advanced: { output_cursor: term(after.output_cursor) } } },
      ...rejectedCases,
    ];
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

const guards = Bun.argv.includes("--guards");
if (Bun.argv.includes("--capture")) {
  for (const { selector, program } of await observe(guards)) {
    await Bun.write(join(import.meta.dir, "..", "cases", `${selector}.json`), `${JSON.stringify(program, null, 2)}\n`);
  }
} else {
  const request = await Bun.stdin.json() as Request;
  if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
  const matched = (await observe(guards)).find(({ program }) => Bun.deepEquals(request.inputs?.step, wireProgram(program)));
  if (!matched) throw new Error("The supplied getter input was not observed in the selected native tests");
  console.log(JSON.stringify({ end: "final", cells: { result: matched.result }, readings: [] }));
}
