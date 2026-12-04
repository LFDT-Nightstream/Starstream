import assert from "node:assert/strict";
import { basename, join, resolve } from "node:path";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = Bun.env.STARSTREAM_REPOSITORY ?? resolve(import.meta.dir, "../../../..");
const transfer = "semantics/starstream-krs/integration/kink/loaded-token-transfer";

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

function gitSource(path: string) {
  const capture = Bun.spawnSync(["git", "-C", repository, "show", `${pin}:${path}`]);
  assert.equal(capture.exitCode, 0, capture.stderr.toString());
  return capture.stdout;
}

function sha256(bytes: Uint8Array) {
  return new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
}

async function verifiedCapture() {
  const sources = [
    [gitSource("examples/pay_to_public_key.star"), "bf29d50d94d7a39ac41577ff756110ea330f5dad728cd30b85ec3d0ee7ef0f62"],
    [gitSource("starstream-to-wasm/tests/inputs/token_attach.star"), "7f7c2675fb39d4a710badadda571ad996a57f4020cceccd568509ed5d307ee5e"],
    [await Bun.file(join(repository, transfer, "prepare.star")).bytes(), "c7a1a46cecf32c17bc20139f5eb4f5ed04cda361d1e8c9eb6e6e52aa8d78b84e"],
    [await Bun.file(join(repository, transfer, "transfer.star")).bytes(), "deb9f01f1f00a9a33328ed8dc3a86d0c9689aa27979a8fff2e1e6154aa9469fe"],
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
  assert.deepEqual(callbacks.map(operation => "Detach" in operation ? operation.Detach.holder : operation.Attach.holder),
    [initial_owner, final_owner]);
  assert.equal(callbacks[0].Detach.token, 0);
  assert.equal(callbacks[1].Attach.token, 0);

  const [root, source, target, token, ...extra] = captured.traces;
  assert.equal(extra.length, 0);
  const events = (history: NativeStep[]) => history.map(({ event }) => event);
  assert.deepEqual(events(root), ["enter_call", "upcast", "attach", "receive_call_result", "return"]);
  for (const holder of [source, target]) assert.deepEqual(events(holder), ["set_storage", "get_storage"]);
  assert.deepEqual(events(token), ["set_storage", "enter_call", "return", "enter_attach", "return", "get_token_storage"]);
  const [load, call, returned, ...pending] = token;
  const [enterAttach, attachReturn, getter] = pending;
  assert.deepEqual(captured.entry, [1, 2, 3, 0]);
  assert.deepEqual(root[1], { event: "upcast", source: 1, result: 4 });
  assert.deepEqual(root[2], { event: "attach", token: 4, destination: 3 });
  const process = captured.traces.indexOf(token);

  // Both holders register the one consume method from the pinned payment contract.
  // The pinned native encoder represents its name hash as eight little-endian u32 limbs.
  const digest = new Bun.CryptoHasher("sha256").update("consume").digest();
  const words = new DataView(digest.buffer, digest.byteOffset, digest.byteLength);
  const method = Array.from({ length: 8 }, (_, index) => words.getUint32(index * 4, true));
  const cases = [
    { id: "captured-pending-attach", tail: [enterAttach, attachReturn, getter],
      reason: "The captured distinct-coordinator scheduler reaches finalization with the attach callback and getter pending." },
    { id: "isolated-getter", tail: [getter],
      reason: "The authored scheduler control removes the two pending callback events and retains the captured getter." },
    { id: "isolated-non-getter", tail: [attachReturn],
      reason: "The authored scheduler control retains a single ordinary return in place of the captured getter." },
  ];
  return cases.map(({ id, tail, reason }) => ({
    id, reason, process, initial_owner, final_owner,
    expectedCalls: [root[0], call, returned, root.at(-1)],
    inputs: { traces: [root, source, target, [load, call, returned, ...tail]],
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

const prepared = await cases();
if (Bun.argv.includes("--capture")) {
  for (const { id, program, reason } of prepared) {
    const path = join(import.meta.dir, "cases", id);
    await Bun.write(path + ".json", JSON.stringify(program, null, 2) + "\n");
    await Bun.write(path + ".toml", `[inputs]
PGM = { "$data-file" = "${basename(path)}.json" }

[provenance]
found_by = "Pinned native attached-token capture and scheduler"
reason = ${JSON.stringify(reason)}
`);
  }
} else {
  const oracle = Bun.env.STARSTREAM_TOKEN_OUTPUT_ORACLE;
  assert.ok(oracle, "Configure the pinned interleaving observer");
  const request = await Bun.stdin.json() as { protocol: string; inputs: { request: unknown } };
  assert.equal(request.protocol, "kink-implementation/6");
  const selected = prepared.find(({ program }) => Bun.deepEquals(program, request.inputs.request));
  assert.ok(selected, "Expected a token storage suffix derived from the saved native capture");
  const run = Bun.spawnSync([oracle], { stdin: Buffer.from(JSON.stringify(selected.inputs)) });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const observed = JSON.parse(run.stdout.toString()) as Outcome;
  if ("read" in observed) {
    assert.equal(observed.process, selected.process);
    assert.deepEqual(observed.output.owner, selected.final_owner);
    assert.equal(observed.output.token, 0);
    // The control's full scheduler output confirms which token events it consumed.
    const calls = observed.execution.filter(({ event }) => event === "enter_call" || event === "return");
    assert.deepEqual(calls, selected.expectedCalls);
  }
  console.log(JSON.stringify({ end: "final", cells: { result: "read" in observed ? observed.read : observed }, readings: [] }));
}
