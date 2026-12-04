import assert from "node:assert/strict";
import { basename, join } from "node:path";
import { runDefinition } from "../../../../../krs-run";
import { loadModuleGraph } from "../../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../run";

type Diagnostic = { module: string; code: string; kind: string };
type Request = Pick<WorkspaceFixture, "source" | "entry_path">;
type Receipt = {
  pin: string;
  oracleSha256: string;
  cases: { source: string; sha256: string; diagnostics: Diagnostic[] }[];
};
type Scalar = "Bool" | "I8" | "I64";
type Carrier = Scalar | `Option<${Scalar}>` | `Tuple<Option<${Scalar}>,Bool>` | "Record<value:I64>";
type LocalUse = { slot: number; site: number; kind: "Read" | "Write"; ty: CheckedType };
type Members = "End" | { More: { head: CheckedType; rest: Members } };
type Tuple = { Tuple: { members: Members } };
type CheckedType = Scalar | Tuple | {
  Enum: { representation: string; variants: { Case: { name: string; payload: "Unit" | Tuple } }[] };
} | { Record: { fields: { Named: { name: string; ty: Scalar } }[] } };
type Observation =
  | { Collected: { uses: { Use: LocalUse }[] } }
  | { Rejected: { problem: { $string: string } } }
  | { Unavailable: { reason: string } };
type ExpectedUse = readonly [LocalUse["kind"], Carrier];
type Outcome =
  | { uses: readonly ExpectedUse[]; executable: boolean; slots?: number }
  | { reason: string };
const readBool = ["Read", "Bool"] as const;
const readI64 = ["Read", "I64"] as const;
const readI8 = ["Read", "I8"] as const;
const readOptionBool = ["Read", "Option<Bool>"] as const;
const readOptionI64 = ["Read", "Option<I64>"] as const;

const expected = {
  "concrete-bool.star": { reason: "return-mismatch" },
  "option-none-binding-conflict-guest.star": { uses: [readBool, readI64], executable: false },
  "integer-dual-width.star": { reason: "return-mismatch" },
  "integer-same-width.star": { uses: [readI8, readI8], executable: true },
  "mutable-dual-use.star": { uses: [readBool, readI64], executable: false },
  "mutable-write-dual-use.star": { uses: [["Write", "I64"], readBool, readI64], executable: false },
  "nested-shadow-type.star": { reason: "assignment-mismatch" },
  "nested-shadow.star": { uses: [readBool, readI64], executable: false },
  "reachable-immutable-structured.star": { uses: [readOptionBool, readOptionI64], executable: false },
  "reachable-mutable-structured.star": {
    uses: [["Write", "Option<Bool>"], readOptionBool, readOptionI64], executable: false,
  },
  "same-scope-shadow-rejected.star": { reason: "duplicate-local" },
  "product-polymorphic-binding.star": {
    uses: [["Read", "Tuple<Option<Bool>,Bool>"], ["Read", "Tuple<Option<I64>,Bool>"]], executable: false,
  },
  "named-record-monomorphic-binding.star": {
    uses: [["Read", "Record<value:I64>"], ["Read", "Record<value:I64>"]], executable: true, slots: 2,
  },
  "unit-helper-selected.star": { uses: [], executable: true },
  "rejected-binding-does-not-open-scheme.star": { reason: "assignment-mismatch" },
} satisfies Record<string, Outcome>;
const codes = new Map([
  ["assignment-mismatch", "E0003"],
  ["duplicate-local", "E0002"],
  ["return-mismatch", "E0009"],
]);

function carrier(ty: CheckedType): Carrier {
  if (typeof ty === "string") {
    assert.ok(["Bool", "I8", "I64"].includes(ty), `Unexpected scalar carrier ${ty}`);
    return ty;
  }
  if ("Record" in ty) {
    assert.deepEqual(ty.Record.fields, [{ Named: { name: "value", ty: "I64" } }]);
    return "Record<value:I64>";
  }
  if ("Tuple" in ty) {
    const fields = ty.Tuple.members;
    assert.ok(fields !== "End" && fields.More.rest !== "End");
    const { head, rest } = fields.More;
    assert.deepEqual(rest.More, { head: "Bool", rest: "End" });
    assert.ok(typeof head !== "string" && "Enum" in head);
    return `Tuple<${optionCarrier(head.Enum)},Bool>`;
  }
  return optionCarrier(ty.Enum);
}

function optionCarrier(type: Extract<CheckedType, { Enum: unknown }>["Enum"]): `Option<${Scalar}>` {
  assert.equal(type.representation, "Option");
  const [none, some] = type.variants;
  assert.equal(type.variants.length, 2);
  assert.deepEqual(none?.Case, { name: "None", payload: "Unit" });
  assert.equal(some?.Case.name, "Some");
  const payload = some?.Case.payload;
  assert.ok(payload && payload !== "Unit");
  assert.ok(payload.Tuple.members !== "End");
  const { head: member, rest } = payload.Tuple.members.More;
  assert.equal(rest, "End");
  assert.equal(typeof member, "string");
  assert.ok(["Bool", "I8", "I64"].includes(member));
  return `Option<${member}>`;
}

function observeKrs(root: string, entry: string, name: string, claim: Outcome): Diagnostic[] {
  const graph = loadModuleGraph(entry, root);
  const [node] = graph.Modules.modules;
  assert.equal(graph.Modules.modules.length, 1);
  assert.ok(node && "Module" in node && node.Module.imports.$map.length === 0);
  const observed = runDefinition("starstream-typecheck", "lexical-schemes",
    "--input", `PGM=${JSON.stringify(node.Module.source)}`, "--input", 'HELPER="choose"');
  assert.ok(observed.cells.observation, observed.reason ?? observed.class);
  const observation = observed.cells.observation as Observation;
  const published = checkGraph(graph);

  if ("reason" in claim) {
    assert.ok("Rejected" in observation, JSON.stringify(observation));
    const reason = observation.Rejected.problem.$string;
    assert.equal(reason, claim.reason);
    assert.equal(published.class, "refused");
    assert.equal(published.cells.outcome, "rejected");
    assert.equal(published.reason, reason);
    assert.deepEqual(published.cells.module_diagnostics, [{ Body: { module: name, reason: claim.reason } }]);
    const code = codes.get(reason);
    assert.ok(code);
    return [{ module: name, kind: "error", code }];
  }

  assert.ok("Collected" in observation, JSON.stringify(observation));
  const uses = observation.Collected.uses.map(({ Use }) => Use);
  assert.deepEqual(uses.map(({ kind, ty }) => [kind, carrier(ty)]), claim.uses);
  assert.ok(uses.every(({ slot, site }) => Number.isSafeInteger(slot) && Number.isSafeInteger(site)));
  const slots = "slots" in claim ? claim.slots : Number(claim.uses.length > 0);
  assert.equal(new Set(uses.map(({ slot }) => slot)).size, slots, "unexpected number of lexical declarations");
  assert.equal(new Set(uses.map(({ site }) => site)).size, uses.length, "each use must have its own source site");
  assert.deepEqual(published.cells.module_diagnostics, []);
  if (claim.executable) {
    assert.equal(published.class, "finished");
    assert.equal(published.cells.outcome, "completed");
    assert.ok(published.cells.typed_module_graph);
  } else {
    assert.equal(published.class, "refused");
    assert.equal(published.cells.outcome, "unsupported");
    assert.equal(published.reason, "polymorphic-lexical-carrier");
  }
  return [];
}

async function observeNative(root: string, entry: string, receipt: Receipt): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.oracleSha256);
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Request };
assert.equal(protocol, "kink-implementation/6");
const name = inputs.entry_path;
assert.ok(Object.hasOwn(expected, name));
const claim = expected[name as keyof typeof expected];
const receipt = await Bun.file(join(import.meta.dir, "scheme-controls-native.json")).json() as Receipt;
assert.equal(receipt.pin, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");
const reference = receipt.cases.find(row => basename(row.source) === name);
assert.ok(reference);
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), reference.sha256);
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(import.meta.dir, reference.source)).bytes()));

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const diagnostics = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, (root, entry) => mode === "--native" ? observeNative(root, entry, receipt) : observeKrs(root, entry, name, claim));
if (mode === "--native") assert.deepEqual(diagnostics, reference.diagnostics);
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
