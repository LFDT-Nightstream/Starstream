import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { join, resolve } from "node:path";
import { parseExactJson, runDefinition } from "../../../krs-run";
import { invokeExport } from "../../../interpret/run";
import { capturedCheckpoint, observeSnapshot } from "../handoffs/guest-transaction";
import {
  bytes, decimal, encodeSnapshot, genesis, normalizeSnapshot, outputInput,
  type Output, type Snapshot,
} from "../handoffs/ledger-snapshot";
import { checkGraph } from "../score-runtime/load-terminal/guest";
import { canonicalJSON } from "../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";

type NativeGlobal = Exclude<Snapshot["modules"][number]["globals"][number], { V128: string }> | { V128: number[] };
type NativeOutput = {
  contract: string;
  instance: string;
  methods: string[];
  storage: string;
  state: (Omit<Snapshot["modules"][number], "globals"> & { globals: NativeGlobal[] })[];
  input: number | null;
};
type Native = {
  contract: { raw: string; canonical: string };
  startup: { network: string; block_count: number; outputs: NativeOutput[]; index_zero: NativeOutput; index_one: NativeOutput | null };
  missing_import: { error: string };
};
type Input = { source: { $hex: string }; entry_path: string; test_name: string; fixture_arguments: number[] };

const observationFile = join(import.meta.dir, "native-decoded.json");
const ledgerManifest = resolve(import.meta.dir, "../../../../starstream-ledger-krs/Cargo.toml");
const sha256 = (input: Uint8Array) => new Bun.CryptoHasher("sha256").update(input).digest("hex");
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
strictEqual(protocol, "kink-implementation/6");
const { test_name: scenario, entry_path: entry } = inputs;
ok(scenario === "genesis" || scenario === "genesis failure");
const fixture = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../../../docs/sdk-genesis-fixture.toml")).text());
const attestation = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "NATIVE-PROVENANCE.toml")).text());
strictEqual(fixture.starstream, attestation.starstream);
strictEqual(entry, fixture.compiler_input.entry);
const source = Buffer.from(inputs.source.$hex, "hex");
strictEqual(source.length, fixture.compiler_input.bytes);
strictEqual(sha256(source), fixture.compiler_input.sha256);

const capture = Bun.env.STARSTREAM_SDK_GENESIS_CAPTURE;
ok(capture, "Set STARSTREAM_SDK_GENESIS_CAPTURE to the verified compiler output directory");
const component = Buffer.from(await Bun.file(join(capture, "score.component.wasm")).arrayBuffer());
const raw = Buffer.from(await Bun.file(join(capture, "contract.sha256")).arrayBuffer());
strictEqual(component.length, fixture.compiler_capture.component_bytes);
strictEqual(sha256(component), fixture.compiler_capture.component_sha256);
strictEqual(sha256(component), attestation.component_sha256);
strictEqual(raw.toString("hex"), attestation.component_sha256);
deepStrictEqual(inputs.fixture_arguments, Array.from(raw));

const saved = Buffer.from(await Bun.file(observationFile).arrayBuffer());
strictEqual(sha256(saved), attestation.native_observation_sha256);
const observed = parseExactJson(saved.toString()) as Native;
strictEqual(observed.contract.raw, raw.toString("hex"));
strictEqual(observed.contract.canonical, fixture.compiler_capture.contract_digest);
const contract = bytes(observed.contract.raw);

const nativeSelector = attestation.native_selector as string;
async function nativeReplay() {
  const executable = Bun.env.STARSTREAM_SDK_GENESIS_NATIVE;
  ok(executable, "Set STARSTREAM_SDK_GENESIS_NATIVE to the attested ledger test executable");
  strictEqual(sha256(new Uint8Array(await Bun.file(executable).arrayBuffer())), attestation.observer_binary_sha256);
  const observerSource = await Bun.file(join(import.meta.dir, "observe-native.rs")).arrayBuffer();
  strictEqual(sha256(new Uint8Array(observerSource)), attestation.observer_source_sha256);
  const run = Bun.spawnSync([executable, nativeSelector, "--exact", "--nocapture"], {
    env: { ...Bun.env, STARSTREAM_SDK_GENESIS_CAPTURE: capture }, stdout: "pipe", stderr: "pipe",
  });
  strictEqual(run.exitCode, 0, run.stderr.toString() + run.stdout.toString());
  const marker = "SDK_GENESIS_OBSERVATION=";
  const frames = run.stdout.toString().split("\n").filter(line => line.startsWith(marker));
  strictEqual(frames.length, 1);
  const actual = parseExactJson(frames[0].slice(marker.length)) as Native;
  deepStrictEqual(actual, observed, "Native replay differs from the attested observation");
  return actual;
}

function methodsAsWords(method: string): Snapshot["methods"][number] {
  const decoded = Buffer.from(bytes(method).$hex, "hex");
  strictEqual(decoded.length, 32);
  return [
    decoded.readBigUInt64LE(0).toString(), decoded.readBigUInt64LE(8).toString(),
    decoded.readBigUInt64LE(16).toString(), decoded.readBigUInt64LE(24).toString(),
  ];
}

function physical(output: NativeOutput): Output {
  strictEqual(output.contract, observed.contract.canonical);
  return encodeSnapshot({
    digest: contract.$hex,
    instance: output.instance,
    methods: output.methods.map(methodsAsWords),
    storage: output.storage,
    input: output.input,
    modules: output.state.map(module => ({
      ...module,
      globals: module.globals.map(global => "V128" in global
        ? { V128: Buffer.from(global.V128).toString("hex") } : global),
    })),
  });
}

function storageFields(storage: string) {
  const encoded = Buffer.from(bytes(storage).$hex, "hex");
  let offset = 0;
  // The first three fields are the suspension point, chips, and mult.
  // Score's two additional continuation fields are native backend representation.
  const fields = [32, 64, 64, 32, 32].map(width => {
    let shift = 0n;
    let value = 0n;
    let octet: number;
    do {
      ok(offset < encoded.length && shift < BigInt(width), "Invalid Score storage field");
      octet = encoded[offset++];
      value |= BigInt(octet & 127) << shift;
      shift += 7n;
    } while (octet & 128);
    if (octet & 64) value -= 1n << shift;
    strictEqual(BigInt.asIntN(width, value), value);
    return value;
  });
  strictEqual(offset, encoded.length);
  return [fields[0].toString(), BigInt.asUintN(64, fields[1]).toString(), BigInt.asUintN(64, fields[2]).toString()];
}

function nativeProjection(actual: Native) {
  if (scenario === "genesis failure") {
    const named = /^contract `([^\x60]+)` not imported$/.exec(actual.missing_import.error);
    strictEqual(named?.[1], actual.contract.canonical);
    return { refusal: "contract-not-imported", contract: actual.contract.raw };
  }

  const { network, outputs, index_zero, index_one, block_count } = actual.startup;
  return {
    logical: outputs.map(output => ({
      instance: output.instance,
      fields: storageFields(output.storage),
      methods: normalizeSnapshot(physical(output)).methods,
    })),
    ledger: {
      network, outputs: outputs.map(physical).map(normalizeSnapshot),
      index_zero: normalizeSnapshot(physical(index_zero)),
      index_one: index_one === null ? null : normalizeSnapshot(physical(index_one)),
      block_zero_absent: block_count === 0,
    },
  };
}

function runLedger(facet: "genesis" | "read" | "funding", inputs: Record<string, unknown>) {
  const flags = Object.entries(inputs).flatMap(([key, value]) => ["--input", `${key}=${JSON.stringify(value)}`]);
  return runDefinition("starstream-ledger-krs", facet, "--manifest-path", ledgerManifest, ...flags);
}

async function krsProjection() {
  const admin = bytes("de7f5ec1c84e76a930b476df44f310c585274a17af4371a23fc9cf3ce9b618f7");
  const call = { Script: { contract, script: fixture.startup.script, arguments: [] } };
  const PGM = { Start: { network: fixture.startup.network, admin, scripts: [call] } };

  if (scenario === "genesis failure") {
    const missing = runLedger("genesis", { PGM });
    strictEqual(missing.class, "refused");
    const result = missing.cells.result as { ImportAbsent: { digest: typeof contract } };
    return { refusal: missing.reason, contract: result.ImportAbsent.digest.$hex };
  }

  const artifact = await checkGraph(source);
  const execution = invokeExport(artifact, { contract: entry, name: call.Script.script, arguments: [] });
  strictEqual(execution.class, "finished", execution.reason);
  const { checkpoint } = capturedCheckpoint(execution);
  deepStrictEqual(checkpoint.resource, { Declared: { module: entry, kind: "Utxo", name: "ScoreProgress" } });
  deepStrictEqual(Object.keys(checkpoint.storage).sort(), ["chips", "mult"]);
  const { chips, mult } = checkpoint.storage as Record<"chips" | "mult", Parameters<typeof decimal>[0]>;
  const logicalOutput = observeSnapshot(checkpoint, contract, "score-progress");
  const logical = [{
    instance: logicalOutput.Snapshot.instance,
    fields: [String(checkpoint.point), decimal(chips), decimal(mult)],
    methods: normalizeSnapshot(logicalOutput).methods,
  }];

  const IMPORTED = { $map: [[contract, bytes(component.toString("hex"))]] };
  const request = runLedger("genesis", { PGM, IMPORTED });
  strictEqual(request.class, "finished", request.reason);
  deepStrictEqual(request.cells.result, { Requested: { call, component: IMPORTED.$map[0][1] } });

  // This reply transports physical native snapshots. The guest above provides the independent logical observation.
  const REPLIES = [{ Returned: { call, outputs: observed.startup.outputs.map(physical) } }];
  const startup = runLedger("genesis", { PGM, IMPORTED, REPLIES });
  strictEqual(startup.class, "finished", startup.reason);
  const { Ready } = startup.cells.result as { Ready: { network: string; admin: typeof admin; outputs: Output[] } };
  deepStrictEqual(Ready.admin, admin);

  const GENESIS = Ready.outputs.map(outputInput);
  const vector = runLedger("read", { PGM: "GetGenesis", GENESIS });
  strictEqual(vector.class, "finished", vector.reason);
  const { GenesisOutputs } = vector.cells.result as { GenesisOutputs: { outputs: Output[] } };
  const zero = runLedger("read", { PGM: { GetInput: { reference: genesis(0) } }, GENESIS });
  strictEqual(zero.class, "finished", zero.reason);
  const { Output: found } = zero.cells.result as { Output: { output: Output } };
  const one = runLedger("read", { PGM: { GetInput: { reference: genesis(1) } }, GENESIS });
  strictEqual(one.class, "refused");
  strictEqual(one.reason, "output-not-found");
  strictEqual(observed.startup.block_count, 0, "The native fixture must initialize an empty block vector");
  const block = runLedger("funding", { PGM: { GetBlock: { height: 0 } }, ADMIN: admin, BLOCKS: [] });
  return {
    logical,
    ledger: {
      network: Ready.network,
      outputs: GenesisOutputs.outputs.map(normalizeSnapshot),
      index_zero: normalizeSnapshot(found.output), index_one: null,
      block_zero_absent: Bun.deepEquals(block.cells.result, { BlockAbsent: { height: 0 } }),
    },
  };
}

const observation = Bun.argv[2] === "--native" ? nativeProjection(await nativeReplay()) : await krsProjection();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(observation) }, readings: [] }));
