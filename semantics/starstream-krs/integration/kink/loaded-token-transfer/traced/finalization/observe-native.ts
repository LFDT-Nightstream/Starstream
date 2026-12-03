import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fixture, nativeOracle, pin, repository } from "../fixture";

type Callback = { token: number; holder: number };
type TraceEvent = { event: string; interface?: number; storage?: number[] };
type Capture = {
  initial_owner: number;
  final_owner: number;
  callbacks: [{ Detach: Callback }, { Attach: Callback }];
  captured: { traces: TraceEvent[][]; result: { stage: string; accepted: boolean } };
};
type Step = {
  GetTokenStorage: {
    checkpoint: { Before: {
      phase: string; call_stack_empty: boolean; abi_read_remaining: number;
      output_cursor: number; next_utxo_id: number; next_token_id: number;
      interfaces: Record<string, number>; owners: Record<string, number>;
      outputs: { Token: { token: number; owner: number; storage: number[] } }[];
    } };
    interface: number;
    storage: number[];
  };
};
type Trace = { states: { state?: { output_cursor: { "#bigint": string } } }[] };

function command(argv: string[], options: { cwd?: string; stdin?: Buffer } = {}) {
  const child = Bun.spawnSync(argv, options);
  assert.equal(child.exitCode, 0, child.stderr.toString() + child.stdout.toString());
  return child.stdout;
}

async function bytes(path: string) {
  return { $hex: Buffer.from(await Bun.file(join(repository, path)).arrayBuffer()).toString("hex") };
}

async function capturedCheckpoint(protocol: string, step: Step) {
  const transfer = "semantics/starstream-krs/integration/kink/loaded-token-transfer";
  const source = await bytes("examples/pay_to_public_key.star");
  const fixture_sources = await Promise.all([
    bytes("starstream-to-wasm/tests/inputs/token_attach.star"),
    bytes(`${transfer}/prepare.star`),
    bytes(`${transfer}/transfer.star`),
  ]);
  const inputs = fixture({
    source, entry_path: "pay_to_public_key.star", workspace: false, fixture_sources,
    fixture_paths: ["token_attach.star", "prepare.star", "transfer.star"],
  });
  const request = Buffer.from(JSON.stringify({ protocol, inputs }));
  const { end, cells }: { end: string; cells: Capture } = JSON.parse(command(
    [nativeOracle, "--distinct-coordinator"], { stdin: request },
  ).toString());
  assert.equal(end, "final");
  const { initial_owner, final_owner, callbacks, captured } = cells;
  assert.deepEqual([captured.result.stage, captured.result.accepted], ["interleave", false]);
  const [root, ...holders] = captured.traces;
  assert.equal(root.at(-1)?.event, "return");
  const getter = holders.pop()?.at(-1);
  assert.ok(getter?.event === "get_token_storage");
  assert.ok(holders.every(history => history.length === 2 &&
    history[0].event === "set_storage" && history[1].event === "get_storage"));
  const token = callbacks[0].Detach.token;
  assert.equal(token, 0);
  assert.equal(callbacks[1].Attach.token, token);
  assert.equal(callbacks[1].Attach.holder, final_owner);
  assert.equal(callbacks[0].Detach.holder, initial_owner);
  assert.notEqual(initial_owner, final_owner);
  const cursor = holders.length;
  const { interface: interfaceId, storage } = getter;
  assert.ok(typeof interfaceId === "number" && Number.isSafeInteger(interfaceId) && storage?.length === 4 && storage.every(Number.isSafeInteger));
  const declaredOwner = step.GetTokenStorage.checkpoint.Before.outputs[0].Token.owner;
  assert.ok(declaredOwner === final_owner || declaredOwner === initial_owner);
  assert.deepEqual(step, { GetTokenStorage: {
    checkpoint: { Before: {
      phase: "Running", call_stack_empty: true, abi_read_remaining: 0,
      output_cursor: cursor, next_utxo_id: holders.length, next_token_id: token + 1,
      interfaces: { [token]: interfaceId }, owners: { [token]: final_owner },
      outputs: [{ Token: { token, owner: declaredOwner, storage } }],
    } },
    interface: interfaceId, storage,
  } });
  return { token, cursor, interfaceId, storage, actualOwner: final_owner, declaredOwner };
}

async function quintGetter(checkpoint: Awaited<ReturnType<typeof capturedCheckpoint>>) {
  const { token, cursor, interfaceId, storage, actualOwner, declaredOwner } = checkpoint;
  const scratch = await mkdtemp(join(tmpdir(), "starstream-transferred-token-getter-"));
  try {
    const spec = "starstream-interleaving-spec/spec";
    for (const file of ["starstream.qnt", "utils.qnt"]) {
      await Bun.write(join(scratch, file), command(["git", "-C", repository, "show", `${pin}:${spec}/${file}`]));
    }
    const words = `List(${storage.join(", ")})`;
    const action = `get_token_storage(${interfaceId}, { value: ${words} })`;
    const code = `module captured_token_getter {
  import starstream.* from "./starstream"
  action checkpoint = {
    state' = {
      tx_phase: Running,
      next_utxo_id: ${cursor},
      next_token_id: ${token + 1},
      output_cursor: ${cursor},
      token_interfaces: Map(Token(${token}) -> ${interfaceId}),
      token_owners: Map(Token(${token}) -> Utxo(${actualOwner})),
      output_tokens: List({ token: ${token}, owner: ${declaredOwner}, storage: ${words} }),
      ...new_tx
    }
  }
  run test_advance = checkpoint.then(${action})
  run test_disabled = checkpoint.then(${action}.fail())
}
`;
    await Bun.write(join(scratch, "captured_token_getter.qnt"), code);
    const quint = join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");
    const success = Bun.spawnSync([quint, "test", "captured_token_getter.qnt",
      "--backend=typescript", "--match=^test_advance$", "--out-itf={test}_{seq}.json"], { cwd: scratch });
    if (success.exitCode === 0) {
      const [path] = [...new Bun.Glob("test_advance_*.json").scanSync(scratch)];
      assert.ok(path);
      const { states }: Trace = await Bun.file(join(scratch, path)).json();
      const advanced = Number(states.at(-1)?.state?.output_cursor["#bigint"]);
      assert.equal(advanced, cursor + 1);
      return { Advanced: { output_cursor: { $int: String(advanced) } } };
    }
    // Require an independent disabled-action observation if the positive run fails.
    command([quint, "test", "captured_token_getter.qnt",
      "--backend=typescript", "--match=^test_disabled$", "--out-itf={test}_{seq}.json"], { cwd: scratch });
    const [path] = [...new Bun.Glob("test_disabled_*.json").scanSync(scratch)];
    assert.ok(path);
    const { states }: Trace = await Bun.file(join(scratch, path)).json();
    assert.equal(states.length, 2);
    assert.equal(Number(states[0].state?.output_cursor["#bigint"]), cursor);
    assert.equal(states[1].state, undefined);
    return "Disabled";
  } finally {
    await rm(scratch, { recursive: true, force: true });
  }
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: { step: Step } };
assert.equal(protocol, "kink-implementation/6");
const result = await quintGetter(await capturedCheckpoint(protocol, inputs.step));
console.log(JSON.stringify({ end: "final", cells: { result }, readings: [] }));
