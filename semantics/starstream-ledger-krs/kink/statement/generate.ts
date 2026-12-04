import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { runDefinition } from "../../../starstream-krs/krs-run";

type Hex = { $hex: string };
type Reference = { Transaction: { digest: Hex; index: number } };
type Origin = "New" | { Continued: { index: number } };
type Snapshot = { Snapshot: { contract: Hex; instance: string; methods: unknown; storage: Hex; modules: unknown[]; input: Origin; tokens: unknown[] } };
type Stored = { index: number; storage: string; root: string[]; methods: number[][] };
type NativeCase = {
  id: string;
  contract: string;
  instance: string;
  script: number[];
  arguments: string[];
  inputs: Stored[];
  outputs: Stored[];
  events: { abi: string; name: string; payload: string }[];
};
type Assembly = { Assemble: {
  inputs: { Hydrated: { reference: Reference; handle: number; snapshot: { "$data-file": string } } }[];
  outcome: unknown;
} };
type Assembled = { inputs: Reference[]; outputs: Snapshot[]; events: { Event: { abi: string; name: string; payload: Hex } }[]; required_signers: unknown[] };

const cases = join(import.meta.dir, "../client/cases");
const generated = join(import.meta.dir, "generated");
const manifest = join(import.meta.dir, "../../Cargo.toml");
const capture = await Bun.file(join(import.meta.dir, "native-observations.json")).json() as { revision: string; cases: NativeCase[] };
const bytes = ($hex: string): Hex => ({ $hex });
const SETUP = "cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc";
const setup = (index: number): Reference => ({ Transaction: { digest: bytes(SETUP), index } });

function words32(words: number[]) {
  const data = Buffer.alloc(4 * words.length);
  words.forEach((word, offset) => data.writeUInt32LE(word, 4 * offset));
  return data;
}

function root(words: string[]): Hex {
  const data = Buffer.alloc(8 * words.length);
  words.forEach((word, offset) => data.writeBigUInt64LE(BigInt(word), 8 * offset));
  return bytes(data.toString("hex"));
}

function method(words: number[]) {
  const data = words32(words);
  const limb = (offset: number) => ({ $int: data.readBigUInt64LE(offset).toString() });
  return { Hash: { first: limb(0), second: limb(8), third: limb(16), fourth: limb(24) } };
}

function storedValue(observed: NativeCase, value: Stored) {
  return { Value: {
    contract: bytes(observed.contract), instance: observed.instance,
    storage: bytes(value.storage), root: root(value.root),
  } };
}

await mkdir(generated, { recursive: true });

async function writeCase(id: string, request: unknown, reason: string) {
  await Promise.all([
    Bun.write(join(generated, `${id}.json`), JSON.stringify(request, null, 2)),
    Bun.write(join(generated, `${id}.toml`), `[inputs]
PGM = { "$data-file" = "${id}.json" }

[provenance]
found_by = "Pinned native ledger bridge and KRS client handoff at ${capture.revision}"
reason = ${JSON.stringify(reason)}
`),
  ]);
}

for (const observed of capture.cases) {
  const { Assemble } = await Bun.file(join(cases, `${observed.id}.json`)).json() as Assembly;
  const inputs = await Promise.all(Assemble.inputs.map(async ({ Hydrated }) => ({ Hydrated: {
    ...Hydrated,
    snapshot: { Snapshot: (await Bun.file(join(cases, Hydrated.snapshot["$data-file"])).json() as {
      "Output::Snapshot": Snapshot["Snapshot"];
    })["Output::Snapshot"] },
  } })));
  const end = runDefinition("starstream-ledger-krs", "client", "--manifest-path", manifest,
    "--input", `PGM=${JSON.stringify({ Assemble: { inputs, outcome: Assemble.outcome } })}`);
  const assembled = (end.cells.result as { Assembled?: Assembled }).Assembled;
  if (end.class !== "finished" || !assembled) throw new Error(`Could not assemble ${observed.id}: ${end.reason ?? end.class}`);
  const { inputs: references, outputs, events, required_signers } = assembled;
  if (references.length !== observed.inputs.length || outputs.length !== observed.outputs.length ||
      required_signers.length !== 0 || events.length !== observed.events.length ||
      !events.every(({ Event }, index) => {
        const native = observed.events[index];
        return Event.abi === native.abi && Event.name === native.name && Event.payload.$hex === native.payload;
      })) {
    throw new Error(`Ledger assembly for ${observed.id} differs from the original native handoff`);
  }

  const statement = { Declared: {
    script: bytes(words32(observed.script).toString("hex")),
    arguments: root(observed.arguments),
    inputs: observed.inputs.map(({ root: r, methods }) => ({ Input: { root: root(r), methods: methods.map(method) } })),
    outputs: observed.outputs.map(({ index, root: r, methods }) => ({
      Output: { id: index, root: root(r), registrations: methods.map(method) },
    })),
    signers: { $set: [] },
  } };
  const loaded = observed.inputs.map(({ index, storage, root: r }, position) => {
    const { reference, snapshot } = inputs[position].Hydrated;
    if (reference.Transaction.digest.$hex !== SETUP || reference.Transaction.index !== index || snapshot.Snapshot.contract.$hex !== observed.contract ||
        snapshot.Snapshot.instance !== observed.instance || snapshot.Snapshot.storage.$hex !== storage) {
      throw new Error(`Loaded native snapshot differs at input ${position} in ${observed.id}`);
    }
    return { Input: { reference: setup(index), snapshot, root: root(r) } };
  });
  const stored = observed.outputs.map((output) => storedValue(observed, output));
  const transaction = { Contents: { inputs: references, outputs, events, nonces: { $map: [] }, required_signers: { $set: [] } } };
  await writeCase(observed.id, { Bind: { transaction, statement, loaded, stored } },
    "Bind the assembled ledger transaction to the native declaration from the same invocation");

  if (observed.id === "continue-a") {
    const [output] = outputs;
    const changedOutput = { Snapshot: { ...output.Snapshot, input: { Continued: { index: observed.inputs[1].index } } } };
    const changed = { Contents: { ...transaction.Contents, outputs: [changedOutput] } };
    await writeCase("swapped-lineage", { Bind: { transaction: changed, statement, loaded, stored } },
      "Change only the recorded previous input while retaining the original native statement");

    const alternate = capture.cases.find(({ id }) => id === "continue-b");
    if (!alternate || alternate.outputs.length !== 1 ||
        alternate.contract !== observed.contract || alternate.instance !== observed.instance) {
      throw new Error("Expected an alternate native storage observation for the same output export");
    }
    const [replacement] = alternate.outputs;
    const changedStorage = { Snapshot: { ...output.Snapshot, storage: bytes(replacement.storage) } };
    const transactionWithChangedStorage = { Contents: { ...transaction.Contents, outputs: [changedStorage] } };
    await writeCase("changed-output-storage", { Bind: {
      transaction: transactionWithChangedStorage, statement, loaded, stored: [storedValue(alternate, replacement)],
    } }, "Replace only encoded output storage with the alternate native observation while retaining the original declaration");
  }
}
