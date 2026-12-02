import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fixtures, packageDirectory, sourceDigest } from "./fixture";

type Fixture = (typeof fixtures)[number];
type Bytes = { $hex: string };
type FixtureInputs = { entry_path: string; source: Bytes; fixture_paths: string[]; fixture_sources: Bytes[]; workspace: boolean };
type CheckedType = "AnyUtxo" | "Unit" | "I64" | { Record: { fields: { Named: { name: string; ty: CheckedType } }[] } };
type SharedType = string | { Record: { fields: { name: string; type: SharedType }[] } };
type NativeHandle = { ResourceHandle: { interface: string; name: string; passing: string } };
type NativeType = string | NativeHandle | { Record: { fields: { name: string; type: NativeType }[] } };
type Parameter<T> = { name: string; type: T };
type Signature<T> = { export: string; parameters: Parameter<T>[]; result: T };
type CheckedGraph = { Modules: { entries: string[]; modules: { Module: {
  id: string; program: { Definitions: { definitions: {
    Script?: { name: string; parameters: { Value: { name: string; ty: CheckedType; slot: number } }[]; result: CheckedType };
  }[] } };
} }[] } };
type NativeObservation = {
  signature: Signature<NativeType>;
  compiled_source_sha256: string;
  canonical_signature: { indirect_parameters: boolean; parameters: string[]; results: string[]; return_pointer: boolean };
  native_template?: { prepared: boolean; export_fref: number };
};

function projectCheckedType(ty: CheckedType): SharedType {
  return typeof ty === "string" ? ty : { Record: { fields: ty.Record.fields.map(({ Named }) => ({
    name: Named.name, type: projectCheckedType(Named.ty),
  })) } };
}

function projectNativeType(ty: NativeType): SharedType {
  if (typeof ty === "string") return ty;
  if ("ResourceHandle" in ty) {
    // The checked graph carries the erased UTXO type. WIT borrow mode is retained by the native-only snapshot.
    assert.deepEqual(ty.ResourceHandle, { interface: "starstream:std/builtin", name: "utxo", passing: "borrow" });
    return "AnyUtxo";
  }
  return { Record: { fields: ty.Record.fields.map(({ name, type }) => ({ name, type: projectNativeType(type) })) } };
}

async function checkDeclaration(inputs: FixtureInputs): Promise<Signature<SharedType>> {
  const [{ loadFixtureGraph }, { elaborateGraph }] = await Promise.all([
    import(join(packageDirectory, "syntax/kink/workspace-fixture.ts")),
    import(join(packageDirectory, "typecheck/run.ts")),
  ]);
  const checked = elaborateGraph(await loadFixtureGraph(inputs)) as CheckedGraph;
  assert.deepEqual(checked.Modules.entries, [inputs.entry_path]);
  assert.equal(checked.Modules.modules.length, 1);
  const { Module } = checked.Modules.modules[0];
  assert.equal(Module.id, inputs.entry_path);
  const scripts = Module.program.Definitions.definitions.flatMap(({ Script }) => Script ? [Script] : []);
  assert.equal(scripts.length, 1);
  const [{ name, parameters, result }] = scripts;
  assert.deepEqual(parameters.map(({ Value }) => Value.slot), [0]);
  return { export: name, parameters: parameters.map(({ Value }) => ({
    name: Value.name, type: projectCheckedType(Value.ty),
  })), result: projectCheckedType(result) };
}

async function nativeObservation(bytes: Buffer, fixture: Fixture, mode: "declaration" | "template"): Promise<NativeObservation> {
  const binary = Bun.env.STARSTREAM_BY_VALUE_ORACLE ?? join(import.meta.dir, ".native-oracle");
  const scratch = await mkdtemp(join(tmpdir(), "starstream-by-value-source-"));
  try {
    const file = join(scratch, fixture.entry);
    await Bun.write(file, bytes);
    const run = Bun.spawnSync([binary, file, mode], { stdout: "pipe", stderr: "pipe" });
    assert.equal(run.exitCode, 0, run.stderr.toString());
    const observed = JSON.parse(run.stdout.toString()) as NativeObservation;
    assert.equal(observed.compiled_source_sha256, fixture.sha256);
    return observed;
  } finally {
    await rm(scratch, { recursive: true, force: true });
  }
}

function canonicalJson(value: unknown) {
  return JSON.stringify(value, (_key, current) => {
    if (current === null || typeof current !== "object" || Array.isArray(current)) return current;
    return Object.fromEntries(Object.keys(current).sort().map((key) => [key, current[key]]));
  });
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: FixtureInputs };
assert.equal(protocol, "kink-implementation/6");
assert.deepEqual(inputs.fixture_paths, []);
assert.deepEqual(inputs.fixture_sources, []);
assert.equal(inputs.workspace, false);
const fixture = fixtures.find(({ entry }) => entry === inputs.entry_path);
assert.ok(fixture, "Expected one of the pinned by-value entry fixtures");
const source = Buffer.from(inputs.source.$hex, "hex");
const sha256 = sourceDigest(source);
assert.equal(sha256, fixture.sha256, "Fixture differs from the pinned source bytes");

const mode = Bun.argv[2];
let observation: unknown;
if (mode === "checked") {
  observation = { source_sha256: sha256, signature: await checkDeclaration(inputs) };
} else {
  assert.ok(mode === "declaration" || mode === "template");
  const observed = await nativeObservation(source, fixture, mode);
  if (mode === "template") {
    assert.ok(observed.native_template?.prepared);
    assert.ok(Number.isInteger(observed.native_template.export_fref) && observed.native_template.export_fref > 0);
    assert.deepEqual(observed.canonical_signature, {
      indirect_parameters: false, parameters: fixture.carriers, results: [], return_pointer: false,
    });
    observation = observed;
  } else {
    const { export: exported, parameters, result } = observed.signature;
    observation = { source_sha256: observed.compiled_source_sha256, signature: {
      export: exported,
      parameters: parameters.map(({ name, type }) => ({ name, type: projectNativeType(type) })),
      result: projectNativeType(result),
    } };
  }
}
// The existing fixture-input definition provides a single string transport cell for projected peer values.
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(observation) }, readings: [] }));
