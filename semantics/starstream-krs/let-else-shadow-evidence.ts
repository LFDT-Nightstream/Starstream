import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import { readToml } from "./kink-evidence";
import { pin as nativePin } from "./interpret/kink/variant-let-else-shadow/provenance";

const obligationId = "execution.record-let-else-fallback-shadowing";
const tupleObligationId = "execution.boolean-tuple-let-else-fallback-shadowing";
const defaultDirectory = join(import.meta.dir, "interpret/kink/variant-let-else-shadow");
const definition = "starstream-diagnostic-input:main";
const sides = {
  native: {
    leaf: ".",
    view: "native-let-else-fallback-slots",
    implementation: "pinned-native-fallback-checker-and-lowering",
  },
  guest: {
    leaf: "guest",
    view: "krs-let-else-fallback-events",
    implementation: "krs-shadow-fallback-guest",
  },
} as const;

const cases = [
  {
    program: "record-fallback-shadow",
    sha256: "aaeb96dd0a53bbdc942d6d314963bb5f44d7c17dde45c56660012acc73ac5b3c",
    fallbackType: "i64",
    native: { phase: "executed", events: [43, 0] },
    guest: [43, -7],
  },
  {
    program: "record-fallback-shadow-distinct-type",
    sha256: "9d8cae3e2422abc1a83348b7a2cae6e66719a29869c5d44be1129650b602f9fe",
    fallbackType: "bool",
    native: { phase: "component-validation", message: "type mismatch: expected i32, found i64" },
    guest: [43, 11],
  },
] as const;

type Side = { leaf: string; view: string; implementation: string };
type FixtureSelector = { entry_path: string; test_name?: string; fixture_arguments?: number[] };
type Flow = {
  spec?: { krs?: { package: string; definition: string } };
  corpus?: { root?: string };
  program?: { id: string; inputs?: Partial<FixtureSelector> & { source?: { $file: string } } }[];
  projection?: { name: string; kind: string; relation?: string }[];
  implementation?: { name: string; views?: { projection: string; required: boolean }[] }[];
};
type Verdict = {
  program: string; view: string; implementation: string; required: boolean;
  outcome: string; verdict: string; request_sha256: string;
};
type Lock = {
  definition?: string;
  compare?: { spec?: { outcome: string }; verdict?: Verdict[] };
};

async function witnessSide(root: string, side: Side) {
  const directory = join(root, side.leaf);
  const [flow, lock] = await Promise.all([
    readToml<Flow>(join(directory, "FLOW.toml")),
    readToml<Lock>(join(directory, "kink.lock")),
  ]);
  const spec = flow.spec?.krs;
  assert.equal(spec && `${spec.package}:${spec.definition}`, definition, `${side.view} FLOW definition`);
  assert.equal(lock.definition, definition, `${side.view} lock definition`);
  assert.equal(lock.compare?.spec?.outcome, "admitted", `${side.view} lock admission`);

  const projection = flow.projection?.filter(({ name }) => name === side.view) ?? [];
  assert.equal(projection.length, 1, `${side.view} FLOW projection`);
  assert.equal(projection[0]!.kind, "end", `${side.view} projection kind`);
  assert.equal(projection[0]!.relation, "snapshot", `${side.view} projection relation`);
  const implementations = flow.implementation?.filter(({ name }) => name === side.implementation) ?? [];
  assert.equal(implementations.length, 1, `${side.view} FLOW implementation`);
  const views = implementations[0]!.views?.filter(({ projection }) => projection === side.view) ?? [];
  assert.equal(views.length, 1, `${side.view} implementation view`);
  assert.equal(views[0]!.required, true, `${side.view} FLOW must require the snapshot`);

  return { directory, flow, verdicts: lock.compare?.verdict ?? [] };
}

async function witnessCase(
  side: Side, witness: Awaited<ReturnType<typeof witnessSide>>, program: string, fixture: string,
  selector: FixtureSelector,
) {
  const label = `${side.view}/${program}`;
  const cases = witness.flow.program?.filter(({ id }) => id === program) ?? [];
  assert.equal(cases.length, 1, `${label} FLOW program`);
  const input = cases[0]!.inputs;
  assert.ok(typeof input?.source?.$file === "string", `${label} must declare its source file`);
  assert.equal(resolve(witness.directory, witness.flow.corpus?.root ?? ".", input.source.$file), fixture,
    `${label} fixture path`);
  assert.equal(input.entry_path, selector.entry_path, `${label} entry path`);
  assert.equal(input.test_name, selector.test_name, `${label} test selector`);
  assert.deepEqual(input.fixture_arguments, selector.fixture_arguments, `${label} call arguments`);

  const rows = witness.verdicts.filter(row =>
    row.program === program && row.view === side.view && row.implementation === side.implementation);
  assert.equal(rows.length, 1, `${label} lock verdict`);
  const [row] = rows;
  assert.equal(row!.required, true, `${label} lock verdict must be required`);
  assert.equal(row!.verdict, "equal", `${label} lock verdict must be equal`);
  assert.equal(row!.outcome, "final", `${label} lock verdict must have a final answer`);
  assert.match(row!.request_sha256, /^[0-9a-f]{64}$/, `${label} request SHA-256`);

  const snapshot = await Bun.file(join(witness.directory, "snapshots", side.view, `${program}.json`)).json() as {
    end?: string; cells?: { diagnostic?: string };
  };
  assert.equal(snapshot.end, "final", `${label} snapshot end`);
  assert.equal(typeof snapshot.cells?.diagnostic, "string", `${label} snapshot observation`);
  return { request: row!.request_sha256, observation: JSON.parse(snapshot.cells!.diagnostic!) as unknown };
}

export async function verifyRecordLetElseShadowEvidence(directory = defaultDirectory) {
  const root = resolve(directory);
  const [native, guest] = await Promise.all([witnessSide(root, sides.native), witnessSide(root, sides.guest)]);

  return Promise.all(cases.map(async ({ program, sha256, fallbackType, native: expectedNative, guest: expectedGuest }) => {
    const file = join(root, "fixtures", `${program}.star`);
    const bytes = await Bun.file(file).bytes();
    const digest = new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
    assert.equal(digest, sha256, `${program} fixture SHA-256`);
    const selector = { entry_path: `${program}.star`, test_name: "Record variant let-else exits" };
    const [nativeCase, guestCase] = await Promise.all([
      witnessCase(sides.native, native, program, file, selector),
      witnessCase(sides.guest, guest, program, file, selector),
    ]);
    assert.equal(nativeCase.request, guestCase.request, `${program} native and guest request SHA-256`);
    const outer = { name: "value", type: fallbackType };
    assert.deepEqual(nativeCase.observation, {
      source_sha256: digest,
      typed: { phase: "accepted", parameter: outer, fallback: outer, success: { name: "value", type: "i64" } },
      lowering: expectedNative,
    }, `${program} frozen native checker and lowering observation`);
    assert.deepEqual(guestCase.observation, { source_sha256: digest, events: expectedGuest },
      `${program} KRS guest observation`);
    return { program, source_sha256: digest, request_sha256: nativeCase.request, native: expectedNative, guest: expectedGuest };
  }));
}

type Dispositions = readonly { id: string; status: string; reference_revision?: string }[];

function checkDisposition(
  obligations: Dispositions,
  id: string,
) {
  const obligation = obligations.find((row) => row.id === id);
  assert.ok(obligation, `Missing inventory obligation ${id}`);
  assert.equal(obligation.status, "native-defect", id);
  assert.equal(obligation.reference_revision, nativePin, `${id} frozen native revision`);
}

export async function verifyRecordLetElseShadowDisposition(
  obligations: readonly { id: string; status: string; reference_revision?: string }[],
) {
  checkDisposition(obligations, obligationId);
  const evidence = await verifyRecordLetElseShadowEvidence();
  return { id: obligationId, evidence };
}

export async function verifyBooleanTupleLetElseShadowDisposition(obligations: Dispositions) {
  checkDisposition(obligations, tupleObligationId);
  const root = join(import.meta.dir, "interpret/kink/boolean-tuple-let-else/shadow");
  const native = {
    leaf: ".", view: "native-boolean-tuple-shadow-result", implementation: "pinned-native-boolean-tuple-core",
  };
  const guest = {
    leaf: ".", view: "krs-boolean-tuple-shadow-result", implementation: "krs-boolean-tuple-guest",
  };
  const entry_path = "tuple-fallback-outer-shadow.star";
  const selector = { entry_path, fixture_arguments: [0] };
  const program = "tuple-fallback-outer-shadow/0";
  const fixture = join(import.meta.dir, "typecheck/kink/boolean-tuple-let-else/fixtures", entry_path);
  const digest = Bun.CryptoHasher.hash("sha256", await Bun.file(fixture).bytes(), "hex");
  assert.equal(digest, "d7fb7d3011c15f789cd0e5357fd4e406db70d9d452e1838b8ae657add75a1bfd");
  const [nativeCase, guestCase] = await Promise.all([
    witnessCase(native, await witnessSide(root, native), program, fixture, selector),
    witnessCase(guest, await witnessSide(root, guest), program, fixture, selector),
  ]);
  assert.equal(nativeCase.request, guestCase.request, `${program} request SHA-256`);
  assert.deepEqual(nativeCase.observation, { source_sha256: digest, argument: 0, result: 0 });
  assert.deepEqual(guestCase.observation, { source_sha256: digest, argument: 0, result: 9 });
  return { id: tupleObligationId, evidence: [{ program, request_sha256: nativeCase.request }] };
}

if (import.meta.main) {
  const [directory, ...extra] = Bun.argv.slice(2);
  assert.equal(extra.length, 0, "Usage: bun let-else-shadow-evidence.ts [shadow corpus directory]");
  console.log(JSON.stringify(await verifyRecordLetElseShadowEvidence(directory), null, 2));
}
