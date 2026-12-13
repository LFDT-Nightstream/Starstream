import assert from "node:assert/strict";
import { join, resolve } from "node:path";

const repository = Bun.env.STARSTREAM_REPOSITORY ?? resolve(import.meta.dir, "../../../../..");

type NativeStep = { event: string };
type Getter = { event: "get_token_storage"; interface: number; storage: number[] };
type NativeCapture = { end: string; cells: {
  distinct_coordinator: boolean;
  initial_owner: number; final_owner: number;
  callbacks: [{ Detach: { token: number; holder: number } }, { Attach: { token: number; holder: number } }];
  captured: { entry: number[]; traces: NativeStep[][] };
} };
type Result = { Read: { interface: number; storage: number[] } } | {
  MissingStorageRead: { process: number; remaining: number };
};
type Outcome = Result | {
  read: Result; process: number; execution: NativeStep[]; input_token: { owner: number };
  output: { owner: number; token: number };
};

function sha256(bytes: Uint8Array) {
  return new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
}

async function verifiedCapture() {
  const sources = [
    [await Bun.file(join(repository, "examples/pay_to_public_key.star")).bytes(), "bf29d50d94d7a39ac41577ff756110ea330f5dad728cd30b85ec3d0ee7ef0f62"],
    [await Bun.file(join(repository, "starstream-to-wasm/tests/inputs/token_attach.star")).bytes(), "7f7c2675fb39d4a710badadda571ad996a57f4020cceccd568509ed5d307ee5e"],
  ] as const;
  for (const [source, expected] of sources) assert.equal(sha256(source), expected);
  const capture = await Bun.file(join(import.meta.dir, "capture.json")).bytes();
  assert.equal(sha256(capture), "7490ada39766ab0f47293a9a56a38afa00bc8731de3326cee14abb5fc8b13bde");
  const decoded = JSON.parse(new TextDecoder().decode(capture), (_key, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) ? JSON.rawJSON(context.source) : value) as NativeCapture;
  assert.equal(decoded.end, "final");
  assert.equal(decoded.cells.distinct_coordinator, true);
  return decoded.cells;
}

async function cases() {
  const { initial_owner, final_owner, callbacks, captured } = await verifiedCapture();
  const [root, source, target, token, ...extra] = captured.traces;
  assert.equal(extra.length, 0);
  const [load, call, returned, ...pending] = token;
  const [enterAttach, attachReturn, getter] = pending;
  const process = captured.traces.indexOf(token);

  const digest = new Bun.CryptoHasher("sha256").update("consume").digest();
  const words = new DataView(digest.buffer, digest.byteOffset, digest.byteLength);
  const method = Array.from({ length: 8 }, (_, index) => words.getUint32(index * 4, true));
  const allCases = [
    { id: "captured-pending-attach", tail: [enterAttach, attachReturn, getter] },
    { id: "isolated-getter", tail: [getter] },
    { id: "isolated-non-getter", tail: [attachReturn] },
    { id: "empty-tail", tail: [] },
    { id: "duplicate-getter", tail: [getter, getter] },
  ];
  const rootWithResources = [
    { ...root[0], resources: { kinds: 22, handles: [1, 2, 3, 0] } },
    ...root.slice(1),
  ];
  const callWithResources = { ...call, resources: { kinds: 0, handles: [0, 0, 0, 0] } };
  return allCases.map(({ id, tail }) => ({
    id, process, initial_owner, final_owner,
    expectedCalls: [rootWithResources[0], callWithResources, returned, rootWithResources.at(-1)],
    inputs: { traces: [rootWithResources, source, target, [load, callWithResources, returned, ...tail]],
      input_methods: [[method], [method]], input_token_owners: [initial_owner] },
    program: { Scan: { process, remaining: tail.map(step => {
      if (step.event === "get_token_storage") {
        const { interface: interfaceId, storage } = step as Getter;
        return { GetTokenStorage: { interface: interfaceId, storage } };
      }
      return { Other: { event: step.event } };
    }) } },
  }));
}

const oracleCmd = Bun.env.STARSTREAM_TOKEN_OUTPUT_ORACLE
  ? [Bun.env.STARSTREAM_TOKEN_OUTPUT_ORACLE]
  : [join(repository, "semantics/starstream-krs/target/debug/starstream-native-oracle"), "--token-output-tail"];
const request = await Bun.stdin.json() as { protocol: string; inputs: { request: unknown } };
assert.equal(request.protocol, "kink-implementation/6");
const selected = (await cases()).find(({ program }) => Bun.deepEquals(program, request.inputs.request));
assert.ok(selected, "Expected a token storage suffix derived from the saved native capture");
const run = Bun.spawnSync(oracleCmd, { stdin: Buffer.from(JSON.stringify(selected.inputs)) });
assert.equal(run.exitCode, 0, run.stderr.toString());
const observed = JSON.parse(run.stdout.toString()) as Outcome;
if ("read" in observed) {
  assert.equal(observed.process, selected.process);
  assert.deepEqual(observed.output.owner, selected.final_owner);
  assert.equal(observed.output.token, 0);
  const calls = observed.execution.filter(({ event }) => event === "enter_call" || event === "return");
  assert.deepEqual(calls, selected.expectedCalls);
}
console.log(JSON.stringify({ end: "final", cells: { result: "read" in observed ? observed.read : observed }, readings: [] }));
