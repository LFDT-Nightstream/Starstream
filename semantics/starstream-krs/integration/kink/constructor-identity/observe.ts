import { join } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { guestOutcome, type ByteString } from "../handoffs/guest-transaction";

const resource = "MethodCallUtxo";
const constructor = "new";
const exportInterface = "method-call-utxo";
const script = "example";
const entry = "minimal-method-call.star";
const variations = [
  ["wide", "x: u64", "7"],
  ["pair", "x: u32, y: u32", "7, 0"],
  ["medium", "x: u32", "7"],
  ["narrow", "x: u8", "7"],
  ["tuple", "x: (u32, u32)", "(7, 0)"],
  ["renamed", "renamed: u64", "7"],
] as const;

type Scalar = "Bool" | `${"I" | "U"}${8 | 16 | 32 | 64}`;
type CheckedType = Scalar | { Tuple: { members: Members } };
type Members = "End" | { More: { head: CheckedType; rest: Members } };
type Value = boolean | number | { Tuple: { members: Value[] } };
type Parameter = { Parameter: { ty: CheckedType } } | { Value: { ty: CheckedType } };
type Definition = { Utxo?: { name: string; parts: { Constructor?: { name: string; parameters: Parameter[] } }[] } };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };
type Create = { handle: number; constructor: { Declared: { module: string; kind: string; name: string } }; arguments: Value[] };
type Observed = { Case: { name: string; identity: number[]; arguments: number[] } };

function requireOne<T>(values: T[], message: string): T {
  if (values.length !== 1) throw new Error(message);
  return values[0];
}

function encodeLength(value: number) {
  const bytes = Buffer.alloc(8);
  bytes.writeBigUInt64LE(BigInt(value));
  return bytes;
}

function writeName(hash: Bun.CryptoHasher, name: string) {
  const bytes = Buffer.from(name);
  hash.update(encodeLength(bytes.length)).update(bytes);
}

function tupleMembers(ty: Exclude<CheckedType, Scalar>): CheckedType[] {
  if (!("Tuple" in ty)) throw new Error(`Unexpected constructor type ${JSON.stringify(ty)}`);
  const types: CheckedType[] = [];
  for (let rest = ty.Tuple.members; rest !== "End"; rest = rest.More.rest) types.push(rest.More.head);
  return types;
}

function structuralType(ty: CheckedType): Buffer {
  const hash = new Bun.CryptoHasher("sha256");
  if (typeof ty === "string") {
    writeName(hash, ty.startsWith("I") ? `s${ty.slice(1)}` : ty.toLowerCase());
  } else {
    writeName(hash, "tuple");
    for (const member of tupleMembers(ty)) hash.update(structuralType(member));
  }
  return hash.digest();
}

function flatten(ty: CheckedType, value: Value): { type: number; words: number[] }[] {
  if (typeof ty !== "string") {
    const types = tupleMembers(ty);
    if (typeof value !== "object" || !("Tuple" in value) || value.Tuple.members.length !== types.length) {
      throw new Error("Expected a tuple value matching the checked parameter");
    }
    return types.flatMap((member, index) => flatten(member, value.Tuple.members[index]));
  }
  const width = ty.endsWith("64") ? 64 : 32;
  const bits = BigInt.asUintN(width, typeof value === "boolean" ? BigInt(value) : BigInt(JSON.stringify(value)));
  const low = Number(bits & 0xffff_ffffn);
  return width === 64 ? [{ type: 0x7e, words: [low, Number(bits >> 32n)] }] : [{ type: 0x7f, words: [low] }];
}

function observeIdentity(types: CheckedType[], values: Value[]) {
  if (types.length !== values.length) throw new Error("Checked constructor call has the wrong arity");
  const flat = types.flatMap((ty, index) => flatten(ty, values[index]));
  const signature = new Bun.CryptoHasher("sha256");
  for (const ty of types) signature.update(structuralType(ty));
  const hash = new Bun.CryptoHasher("sha256").update("starstream:constructor\0").update(Buffer.alloc(32));
  writeName(hash, exportInterface);
  writeName(hash, constructor);
  hash.update(encodeLength(flat.length)).update(Uint8Array.from(flat.map(({ type }) => type))).update(signature.digest());
  const digest = hash.digest();
  const identity = Array.from({ length: 8 }, (_, index) => digest.readUInt32LE(index * 4));
  const args = flat.flatMap(({ words }) => words);
  if (args.length > 4) throw new Error("The constructor fixture requires an inline argument root");
  return { identity, arguments: [...args, ...Array(4 - args.length).fill(0)] };
}

async function observeKrs(cases: { name: string; source: ByteString }[]): Promise<Observed[]> {
  const observations: Observed[] = [];
  for (const { name, source } of cases) {
    const sourceGraph = await loadFixtureGraph({ source, entry_path: entry, workspace: false, fixture_paths: [], fixture_sources: [] });
    const graph = elaborateGraph(sourceGraph) as Graph;
    const module = requireOne(graph.Modules.modules.map((term) => "Module" in term ? term.Module : term.Linked)
      .filter(({ id }) => id === entry), "Expected the checked source module");
    const definitions = module.program.Definitions.definitions;
    const utxo = requireOne(definitions.flatMap(({ Utxo }) => Utxo?.name === resource ? [Utxo] : []), "Expected the checked UTXO");
    const member = requireOne(utxo.parts.flatMap(({ Constructor }) => Constructor?.name === constructor ? [Constructor] : []),
      "Expected the checked constructor");
    const types = member.parameters.map((parameter) => "Parameter" in parameter ? parameter.Parameter.ty : parameter.Value.ty);
    const end = invokeExport(graph, { contract: entry, name: script, arguments: [] });
    if (end.class !== "finished" || !("Returned" in guestOutcome(end))) throw new Error(`KRS guest did not return in ${name}`);
    const guest = end.cells.guest as { trace: { instance_events: { Create?: Create }[] } };
    const call = requireOne(guest.trace.instance_events.flatMap(({ Create }) => Create ? [Create] : []),
      "Expected one constructor call from the guest");
    const target = call.constructor.Declared;
    if (target.module !== entry || target.kind !== "Constructor" || target.name !== `${resource}::${constructor}`) {
      throw new Error(`Unexpected constructor ${JSON.stringify(target)}`);
    }
    observations.push({ Case: { name, ...observeIdentity(types, call.arguments) } });
  }
  return observations;
}

function observeNative(protocol: string, cases: { name: string; source: ByteString }[]): Observed[] {
  const binary = join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
  const run = Bun.spawnSync([binary, "--constructor-identity"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: { resource, constructor, script, cases } })),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (run.exitCode !== 0) throw new Error(run.stderr.toString().trim());
  return (parseExactJson(run.stdout.toString()) as { cells: { observations: Observed[] } }).cells.observations;
}

function verify(observations: Observed[]) {
  const cases = new Map(observations.map(({ Case }) => [Case.name, Case]));
  if (cases.size !== variations.length || observations.length !== variations.length) throw new Error("Expected all constructor cases");
  const caseValues = (name: string) => {
    const observed = cases.get(name);
    if (!observed) throw new Error(`Missing constructor case ${name}`);
    return observed;
  };
  const same = (left: number[], right: number[]) => left.length === right.length && left.every((value, i) => value === right[i]);
  const wide = caseValues("wide");
  for (const [name] of variations) {
    if (!same(caseValues(name).arguments, wide.arguments)) throw new Error(`Different inline argument root in ${name}`);
  }
  for (const [left, right] of [["wide", "pair"], ["medium", "narrow"], ["tuple", "pair"]]) {
    if (same(caseValues(left).identity, caseValues(right).identity)) throw new Error(`Constructor identity conflated ${left} and ${right}`);
  }
  if (!same(wide.identity, caseValues("renamed").identity)) throw new Error("Formal parameter renaming changed constructor identity");
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: { source: ByteString } };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
const base = Buffer.from(inputs.source.$hex, "hex").toString();
const cases = variations.map(([name, parameters, argumentsText]) => {
  const source = base.replace("initial: u64", parameters).replace("::new(55)", `::new(${argumentsText})`);
  if (source === base) throw new Error(`Cannot instantiate source fixture ${name}`);
  return { name, source: { $hex: Buffer.from(source).toString("hex") } };
});
const observations = Bun.argv[2] === "--native" ? observeNative(protocol, cases) : await observeKrs(cases);
verify(observations);
console.log(JSON.stringify({ end: "final", cells: { observations }, readings: [] }));
