import { packageDirectory } from "../../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { checkAst, checkGraph } from "../../../../run";
import type { ParseModuleSource } from "../../../../../syntax/module-graph";

export type Inputs = Pick<WorkspaceFixture, "source"> & {
  entry_path?: string;
  workspace?: boolean;
  fixture_paths?: WorkspaceFixture["fixture_paths"];
  fixture_sources?: WorkspaceFixture["fixture_sources"];
};
type Span = { module: string; start: number; end: number };
type Diagnostic = { kind: "warning" | "error"; module: string; code: string; primary?: Span };
type Phase = "accepted" | "type-rejected";
export type Report = { facet: "main" | "graph"; phase: Phase; diagnostics: Diagnostic[] };
type UnlocatedWarning = { UnnecessaryDisclosure: { site: unknown } };
type Warning = UnlocatedWarning | { At: { warning: UnlocatedWarning; origin: { Span: Span } } };
type BodyWarnings = { warnings: Warning[] };
type Routine = BodyWarnings & { name: string };
type MethodIdentity = { UtxoHelper: { index: number; owner: { Declared: { kind: string; module: string; name: string } } } };
type MemberReport =
  | { Constructor: Routine }
  | { Method: Routine }
  | { PrivateMethod: Routine & { declaration: MethodIdentity } }
  | { AbiMethods: { abi: string; members: { Method: Routine }[] } };
type TokenReport = { TokenMember: Routine & { kind: string } };
type TestDescription = "Anonymous" | { Named: { value: string } };
type TestReport = BodyWarnings & { position: number; description: TestDescription };
type OwnerReport = { module: string; body: string };
type AssertOwners = (entry: string, facet: Report["facet"], owners: OwnerReport[]) => void;
type DeclarationReport =
  | { Routine: Routine }
  | { Utxo: { utxo: string; members: MemberReport[] } }
  | { Token: { token: string; members: TokenReport[] } }
  | { Test: TestReport };
type GraphReport = { Reported: { module: string; declaration: DeclarationReport } };
type BodyDiagnostic = { Body: { module: string; reason: string } };

const errors = new Map([
  ["explicit-disclosure-required", "E0045"],
  ["public-binding-requires-disclosure", "E0045"],
  ["unbound-name", "E0001"],
]);

function phase(result: { class: string; reason?: string; cells: Record<string, unknown> }): Phase {
  if (result.class === "finished" && result.cells.outcome === "completed") return "accepted";
  if (result.class === "refused" && result.cells.outcome === "rejected") return "type-rejected";
  throw new Error(`Unclassified checker result ${result.class}/${result.reason ?? ""}`);
}

function warningBodies(module: string, facet: Report["facet"], declaration: DeclarationReport): (BodyWarnings & { body: string })[] {
  if ("Routine" in declaration) {
    return [{ body: declaration.Routine.name, warnings: declaration.Routine.warnings }];
  }
  if ("Test" in declaration) {
    const { position, description, warnings } = declaration.Test;
    if (!Number.isSafeInteger(position) || position < 0) throw new Error("Expected a source test position");
    const name = description === "Anonymous" ? "<anonymous>" : description.Named.value;
    return [{ body: `test[${position}]:${name}`, warnings }];
  }
  if ("Token" in declaration) {
    return declaration.Token.members.map(({ TokenMember: { name, kind, warnings } }) =>
      ({ body: `${declaration.Token.token}::${kind}:${name}`, warnings }));
  }
  const { utxo, members } = declaration.Utxo;
  return members.flatMap((member) => {
    if ("Constructor" in member) {
      return [{ body: `${utxo}::constructor:${member.Constructor.name}`, warnings: member.Constructor.warnings }];
    }
    if ("Method" in member) {
      return [{ body: `${utxo}::public:${member.Method.name}`, warnings: member.Method.warnings }];
    }
    if ("AbiMethods" in member) {
      const { abi, members } = member.AbiMethods;
      return members.map(({ Method: { name, warnings } }) => ({ body: `${utxo}::abi:${abi}::${name}`, warnings }));
    }
    const { name, warnings, declaration } = member.PrivateMethod;
    const { index, owner: { Declared: owner } } = declaration.UtxoHelper;
    if (!Number.isSafeInteger(index) || index < 0 || owner.kind !== "Utxo" || owner.name !== utxo ||
        owner.module !== (facet === "main" ? "" : module)) {
      throw new Error("Invalid private UTXO method warning identity");
    }
    return [{ body: `${utxo}::private[${index}]:${name}`, warnings }];
  });
}

function warnings(module: string, facet: Report["facet"], declaration: DeclarationReport, owners: OwnerReport[]): Diagnostic[] {
  return warningBodies(module, facet, declaration).flatMap(({ body, warnings }) => warnings.map((warning) => {
    const located: { warning: UnlocatedWarning; origin?: { Span: Span } } = "At" in warning ? warning.At : { warning };
    if (located.warning.UnnecessaryDisclosure?.site === undefined) {
      throw new Error("Expected an unnecessary-disclosure checker warning with a body site");
    }
    const primary = located.origin?.Span;
    if (located.origin && primary?.module !== module) throw new Error("Warning source module differs from its checker owner");
    owners.push({ module, body });
    return { kind: "warning", module, code: "W0001", ...(primary ? { primary } : {}) };
  }));
}

function problem(module: string, reason: string | undefined): Diagnostic {
  const code = reason === undefined ? undefined : errors.get(reason);
  if (code === undefined) throw new Error("No native diagnostic code mapped for " + reason);
  return { kind: "error", module, code };
}

export async function checkerReports(inputs: Inputs, assertOwners?: AssertOwners, parse?: ParseModuleSource): Promise<Report[]> {
  const entryPath = inputs.entry_path ?? "main.star";
  const graph = await loadFixtureGraph({
    source: inputs.source,
    entry_path: entryPath,
    workspace: inputs.workspace ?? false,
    fixture_paths: inputs.fixture_paths ?? [],
    fixture_sources: inputs.fixture_sources ?? [],
  }, parse);
  const reports: Report[] = [];
  const modules = graph.Modules.modules;
  if (modules.length === 1 && "Module" in modules[0]) {
    const result = checkAst(modules[0].Module.source);
    const observedPhase = phase(result);
    const owners: OwnerReport[] = [];
    const diagnostics = (result.cells.warnings as DeclarationReport[]).flatMap((report) => warnings(entryPath, "main", report, owners));
    assertOwners?.(entryPath, "main", owners);
    if (observedPhase === "type-rejected") diagnostics.push(problem(entryPath, result.reason));
    reports.push({ facet: "main", phase: observedPhase, diagnostics });
  }
  const result = checkGraph(graph);
  const observedPhase = phase(result);
  const owners: OwnerReport[] = [];
  const diagnostics = (result.cells.warnings as GraphReport[]).flatMap(({ Reported }) =>
    warnings(Reported.module, "graph", Reported.declaration, owners)
  );
  assertOwners?.(entryPath, "graph", owners);
  if (observedPhase === "type-rejected") {
    const failures = result.cells.module_diagnostics as BodyDiagnostic[];
    if (failures.length === 0) {
      const failedModule = result.cells.module_id;
      if (typeof failedModule !== "string" || !failedModule) throw new Error("Graph refusal without an active module");
      diagnostics.push(problem(failedModule, result.reason));
    }
    for (const { Body } of failures) diagnostics.push(problem(Body.module, Body.reason));
  }
  reports.push({ facet: "graph", phase: observedPhase, diagnostics });
  return reports;
}

function nativeReports(request: string): Report[] {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? `${packageDirectory}target/debug/starstream-native-oracle`;
  const result = Bun.spawnSync([oracle, "--disclosure-warning-diagnostics"], { stdin: Buffer.from(request) });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { reports: Report[] }).reports;
}

export async function runWarningObservation(native: boolean, assertOwners?: AssertOwners) {
  const request = await Bun.stdin.text();
  const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: Inputs };
  if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
  const reports = native ? nativeReports(request) : await checkerReports(inputs, assertOwners);
  const diagnostic = JSON.stringify(reports.map(({ facet, phase, diagnostics }) => ({
    facet, phase, diagnostics: diagnostics.map(({ kind, module, code }) => ({ kind, module, code })),
  })));
  console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
}

if (import.meta.main) await runWarningObservation(Bun.argv[2] === "--native");
