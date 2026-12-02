import { createHash } from "node:crypto";
import { basename, dirname, join, relative, resolve } from "node:path";
import { parseArgs } from "node:util";
import { loadWitnesses, readToml } from "./kink-evidence.ts";
import { checkProgramInputs, findProgram, missingProgram, savedEvidence, type CasePresence, type Flow, type SavedEvidence, type Witnesses } from "./kink-program-presence.ts";
import {
  auditArtifactPresence, type ArtifactFamilyReport, type ArtifactFixture, type ArtifactSettings,
  type EmbeddedObservations, type SnapshotMapping, type SnapshotObservations,
} from "./upstream-artifact-presence.ts";
import { auditRuntimePresence, type AssertionPresenceSettings, type RuntimeFamilyReport } from "./upstream-runtime-presence.ts";
import {
  auditMappedPresence, type MappedFamily, type MappedFamilyReport, type MappedObservation,
  type PartialEvidence, type PresenceDisposition,
} from "./upstream-mapped-presence.ts";
import {
  auditBoundaryPresence, auditTargetPresence, type ReferenceFamilyReport, type ReferenceTarget, type TargetMigration,
} from "./upstream-reference-presence.ts";

type Family = { id: string; native_suite: string; corpus: string; selector_count: number };
type NativeCase = SnapshotMapping & { test: string; selector?: string };
type Mapping = { native_source: string; native_module?: string; corpus?: string; cases: NativeCase[] };
type Binding = { source: string; selector: string; program: string; corpus: string };
type Migration = TargetMigration & {
  census: string;
  presence_family: Family[];
  mapped_presence_family: MappedFamily[];
  mapped_presence_partial?: PartialEvidence[];
  disposition: PresenceDisposition[];
  artifact_presence: ArtifactSettings;
  assertion_presence: AssertionPresenceSettings;
  mapping: Mapping[];
  snapshot_observation_evidence?: SnapshotObservations;
  embedded_observation_evidence?: EmbeddedObservations;
  observation_evidence?: MappedObservation[];
};
type Census = {
  starstream: string;
  suite: { id: string; source: string; passed: string[]; failed: string[]; ignored: string[] }[];
  wasm_snapshot: ArtifactFixture[];
};
type NativeCoreReceipt = {
  starstream: string;
  suites: number;
  suite_ids: string[];
  passed: number;
  failed: number;
  ignored: number;
  normalized_selector_sha256: string;
};
type CaseReport = Binding & CasePresence & SavedEvidence;
type FamilyReport = Omit<Family, "selector_count"> & {
  denominator: number;
  present: number;
  inputReady: number;
  unavailable: number;
  savedRun: number;
  compared: number;
  agreed: number;
  rows: CaseReport[];
};
type OpenSelector = {
  suite: string;
  selector: string;
  source: string;
  present: boolean;
  inputReady: boolean;
  compared: boolean;
  disposition?: Pick<PresenceDisposition, "status" | "reason" | "evidence">;
};
export type UpstreamPresenceSummary = {
  baseline: string;
  target: string;
  rust: { passed: number; failed: number; ignored: number };
  targetNativeCore?: {
    revision: string;
    suites: number;
    total: number;
    passed: number;
    failed: number;
    ignored: number;
  };
  boundaryPasses: number;
  wasmFixtures: number;
  embeddedTests: number;
  targetSelectors: number;
  scope: { auditedRustSelectors: number; unauditedRustPasses: number; outsideSemanticSlice: number };
  families: (FamilyReport | RuntimeFamilyReport | MappedFamilyReport)[];
  openSelectors: OpenSelector[];
  artifactFamilies: ArtifactFamilyReport[];
  referenceFamilies: ReferenceFamilyReport[];
  savedEvidenceIssues: { corpus: string; reason: string }[];
};

const workspace = import.meta.dir;
const repository = resolve(workspace, "../..");
const docs = join(workspace, "docs");

function spelling(module: string | undefined, row: NativeCase): string {
  return row.selector ?? (module ? `${module}::${row.test}` : row.test);
}

function belongsTo(source: string, suite: Census["suite"][number], selector: string): boolean {
  if (suite.source === source) return true;
  const module = relative(dirname(suite.source), source);
  if (basename(suite.source) !== "lib.rs" || module.startsWith("../") || !module.endsWith(".rs")) return false;
  return selector.startsWith(`${module.replace(/(?:\/mod)?\.rs$/, "").replaceAll("/", "::")}::`);
}

async function presence(binding: Binding, flow: Flow | undefined): Promise<CasePresence> {
  if (!flow) return missingProgram("corpus manifest missing");
  const root = resolve(workspace, binding.corpus, flow.corpus?.root ?? ".");
  const { program } = await findProgram(root, binding.program, flow);
  return program ? checkProgramInputs(program, root, flow) : missingProgram("exact program declaration missing");
}

function auditNativeCoreReceipt(
  receipt: NativeCoreReceipt | undefined, target: string, suites: Census["suite"],
): UpstreamPresenceSummary["targetNativeCore"] {
  if (!receipt) return undefined;
  const ids = new Set(receipt.suite_ids);
  const selections = suites.filter(({ id }) => ids.has(id))
    .map(({ id, passed, failed, ignored }) => ({
      id, passed: [...passed].sort(), failed: [...failed].sort(), ignored: [...ignored].sort(),
    }))
    .sort((left, right) => left.id.localeCompare(right.id));
  const digest = createHash("sha256").update(JSON.stringify(selections)).digest("hex");
  const passed = selections.reduce((total, row) => total + row.passed.length, 0);
  const failed = selections.reduce((total, row) => total + row.failed.length, 0);
  const ignored = selections.reduce((total, row) => total + row.ignored.length, 0);
  if (receipt.starstream !== target || ids.size !== receipt.suite_ids.length ||
      selections.length !== ids.size || selections.length !== receipt.suites ||
      digest !== receipt.normalized_selector_sha256 ||
      passed !== receipt.passed || failed !== receipt.failed || ignored !== receipt.ignored) {
    throw new Error("Native core receipt differs from the target pin or the recorded selector census");
  }
  return { revision: target, suites: selections.length, total: passed + failed + ignored, passed, failed, ignored };
}

export async function auditUpstreamPresence(familyId?: string): Promise<UpstreamPresenceSummary> {
  const [migration, inventory, nativeBaseline] = await Promise.all([
    readToml<Migration>(join(docs, "kink-upstream-migration.toml")),
    readToml<{ corpora: Record<string, string>; obligation: { id: string }[] }>(join(docs, "parity-inventory.toml")),
    readToml<{
      starstream: string;
      target_core?: NativeCoreReceipt;
      boundary: { runtime_e2e: { source: string; passed: string[]; intended_rejection: string[] } };
    }>(
      join(docs, "native-baseline.toml")),
  ]);
  const census = await readToml<Census>(join(docs, migration.census));
  if (migration.baseline !== census.starstream || nativeBaseline.starstream !== census.starstream) {
    throw new Error("Migration, native census, and supplemental runs use different baseline revisions");
  }
  const families = migration.presence_family.filter(({ id }) => !familyId || id === familyId);
  const mappedFamilies = migration.mapped_presence_family.filter(({ id }) => !familyId || id === familyId);
  const auditTarget = familyId === undefined || familyId === "target-delta";
  const auditBoundary = familyId === undefined || familyId === "native-boundary";
  const auditArtifacts = familyId === undefined || familyId === "wasm-fixtures" || familyId === "embedded-tests" ||
    mappedFamilies.some(({ artifact_wrappers }) => artifact_wrappers);
  const auditRuntime = familyId === undefined || migration.assertion_presence.family.some(({ id }) => id === familyId);
  if (!families.length && !mappedFamilies.length && !auditArtifacts && !auditRuntime && !auditTarget && !auditBoundary) {
    throw new Error(`Unknown presence family ${familyId}`);
  }
  if (new Set(families.map(({ id }) => id)).size !== families.length) throw new Error("Duplicate presence family ID");

  const allBindings = migration.mapping.flatMap(({ native_source: source, native_module, corpus, cases }) =>
    cases.flatMap((row): Binding[] => {
      const directory = row.corpus ?? corpus;
      const selector = spelling(native_module, row);
      return directory ? [{ source, selector, program: row.case ?? selector, corpus: directory }] : [];
    }));
  const registry = new Map(Object.entries(inventory.corpora).map(([alias, file]) =>
    [relative(workspace, resolve(repository, dirname(file))), alias]));
  const directories = new Set(families.map(({ corpus }) => corpus));
  const scopedSelectors = new Set(allBindings.filter(({ corpus }) => directories.has(corpus))
    .map(({ source, selector }) => JSON.stringify([source, selector])));
  const related = allBindings.filter(({ source, selector }) => scopedSelectors.has(JSON.stringify([source, selector])));
  const flows = new Map(await Promise.all([...new Set(related.map(({ corpus }) => corpus))].map(async (corpus) => {
    const file = join(workspace, corpus, "FLOW.toml");
    return [corpus, await Bun.file(file).exists() ? await readToml<Flow>(file) : undefined] as const;
  })));
  const availableLocks = [...flows.keys()].flatMap((corpus) => {
    const alias = registry.get(corpus);
    return alias === undefined ? [] : [[alias, inventory.corpora[alias]] as const];
  });
  const witnesses: Witnesses = new Map();
  const savedEvidenceIssues: UpstreamPresenceSummary["savedEvidenceIssues"] = [];
  await Promise.all(availableLocks.map(async ([alias, path]) => {
    if (!await Bun.file(resolve(repository, path)).exists()) return;
    try {
      const lock = (await loadWitnesses({ [alias]: path })).get(alias);
      if (lock) witnesses.set(alias, lock);
    } catch (error) {
      savedEvidenceIssues.push({ corpus: alias, reason: String(error) });
    }
  }));
  savedEvidenceIssues.sort((left, right) => left.corpus.localeCompare(right.corpus));

  const seen = new Set<string>();
  const reports = await Promise.all(families.map(async ({ selector_count, ...family }): Promise<FamilyReport> => {
    const suite = census.suite.find(({ id }) => id === family.native_suite);
    if (!suite) throw new Error(`Unknown native census suite ${family.native_suite}`);
    const bindings = related.filter(({ corpus }) => corpus === family.corpus);
    if (bindings.length !== selector_count) {
      throw new Error(`${family.id} has ${bindings.length} mapped selectors, expected ${selector_count}`);
    }
    const rows = await Promise.all(bindings.map(async (binding) => {
      const identity = JSON.stringify([suite.id, binding.selector]);
      if (!suite.passed.includes(binding.selector) || !belongsTo(binding.source, suite, binding.selector) || seen.has(identity)) {
        throw new Error(`Invalid or duplicate mapped native selector ${family.native_suite}::${binding.selector}`);
      }
      seen.add(identity);
      const initial = await presence(binding, flows.get(binding.corpus));
      const variants = related.filter(({ source, selector }) => source === binding.source && selector === binding.selector);
      const peerRefs = migration.observation_evidence?.filter(({ native_suite, native_source }) =>
        native_suite === family.native_suite && native_source === binding.source).flatMap(({ cases }) =>
          cases.filter(({ selector }) => selector === binding.selector).flatMap(({ peer_evidence = [] }) => peer_evidence)) ?? [];
      const evidence = await Promise.all(variants.map(async (variant) => {
        const flow = flows.get(variant.corpus);
        const registration = variant === binding ? initial : await presence(variant, flow);
        return registration.present ? savedEvidence(variant.program, flow, registry.get(variant.corpus), witnesses, peerRefs) : undefined;
      }));
      return {
        ...binding,
        ...initial,
        savedRun: evidence.some((saved) => saved?.savedRun),
        compared: evidence.some((saved) => saved?.compared),
        agreed: evidence.some((saved) => saved?.agreed),
      };
    }));
    return {
      ...family,
      denominator: selector_count,
      present: rows.filter((row) => row.present).length,
      inputReady: rows.filter((row) => row.inputReady).length,
      unavailable: rows.filter((row) => row.present && !row.inputReady).length,
      savedRun: rows.filter((row) => row.savedRun).length,
      compared: rows.filter((row) => row.compared).length,
      agreed: rows.filter((row) => row.agreed).length,
      rows,
    };
  }));
  const artifacts = auditArtifacts ? await auditArtifactPresence(
    migration.artifact_presence, census.wasm_snapshot,
    migration.mapping.filter(({ native_source }) => native_source === migration.artifact_presence.native_source)
      .flatMap(({ cases }) => cases),
    migration.snapshot_observation_evidence ?? [], migration.embedded_observation_evidence ?? [], inventory.corpora,
  ) : undefined;
  const runtime = auditRuntime ? await auditRuntimePresence(
    migration.assertion_presence, familyId, census.suite, migration.mapping, inventory.corpora,
  ) : undefined;
  const mapped = await auditMappedPresence(
    mappedFamilies, census.suite, migration.mapping, migration.disposition, migration.observation_evidence ?? [],
    migration.mapped_presence_partial ?? [], artifacts?.families.find(({ id }) => id === "wasm-fixtures"), inventory.corpora,
  );
  const referenceFamilies = await Promise.all([
    ...(auditTarget ? [readToml<{ reference_target: ReferenceTarget; package_gate: { id: string }[] }>(
      join(docs, "semantics-roadmap.toml"),
    ).then(({ reference_target, package_gate }) => auditTargetPresence(migration, reference_target,
      new Set(package_gate.map(({ id }) => id)), new Set(inventory.obligation.map(({ id }) => id)), inventory.corpora))] : []),
    ...(auditBoundary ? [auditBoundaryPresence(census.starstream, nativeBaseline.boundary.runtime_e2e, census.suite,
      migration.mapping, migration.observation_evidence ?? [], inventory.corpora)] : []),
  ]);
  for (const report of [...(runtime?.reports ?? []), ...mapped.reports]) {
    for (const { selector } of report.rows) {
      const identity = JSON.stringify([report.native_suite, selector]);
      if (seen.has(identity)) throw new Error(`Duplicate mapped native selector ${report.native_suite}::${selector}`);
      seen.add(identity);
    }
  }
  savedEvidenceIssues.push(...(artifacts?.issues ?? []), ...(runtime?.issues ?? []), ...mapped.issues,
    ...referenceFamilies.flatMap(({ issues }) => issues));
  savedEvidenceIssues.sort((left, right) => left.corpus.localeCompare(right.corpus));
  const rust = {
    passed: census.suite.reduce((count, { passed }) => count + passed.length, 0),
    failed: census.suite.reduce((count, { failed }) => count + failed.length, 0),
    ignored: census.suite.reduce((count, { ignored }) => count + ignored.length, 0),
  };
  const familyReports = [...reports, ...(runtime?.reports ?? []), ...mapped.reports];
  const openSelectors = familyReports.flatMap(({ native_suite: suite, rows }): OpenSelector[] =>
    rows.filter((row) => !row.agreed && !("excluded" in row && row.excluded)).map((row) => {
      const { selector, source, present, inputReady, compared } = row;
      const dispositions = migration.disposition.filter((entry) =>
        entry.native_source === source && (!entry.native_suite || entry.native_suite === suite) &&
        (entry.test === selector || entry.tests?.includes(selector)));
      if (dispositions.length > 1) throw new Error(`Multiple dispositions for ${suite}::${selector}`);
      const disposition = dispositions[0];
      return { suite, selector, source, present, inputReady, compared, disposition: disposition && {
        status: disposition.status, reason: disposition.reason, evidence: disposition.evidence,
      } };
    }));
  return {
    baseline: census.starstream,
    target: migration.target,
    rust,
    targetNativeCore: auditNativeCoreReceipt(nativeBaseline.target_core, migration.target, census.suite),
    boundaryPasses: nativeBaseline.boundary.runtime_e2e.passed.length,
    wasmFixtures: census.wasm_snapshot.length,
    embeddedTests: census.wasm_snapshot.reduce((count, { embedded }) => count + embedded.length, 0),
    targetSelectors: new Set(migration.target_delta.flatMap(({ native_source, tests }) =>
      tests.map((test) => JSON.stringify([native_source, test])))).size,
    scope: {
      auditedRustSelectors: seen.size, unauditedRustPasses: rust.passed - seen.size,
      outsideSemanticSlice: mapped.reports.reduce((sum, { excluded }) => sum + excluded, 0),
    },
    families: familyReports,
    openSelectors,
    artifactFamilies: artifacts?.families.filter(({ id }) => !familyId || familyId === id) ?? [],
    referenceFamilies: referenceFamilies.map(({ report }) => report),
    savedEvidenceIssues,
  };
}

if (import.meta.main) {
  const { values } = parseArgs({ options: {
    family: { type: "string" },
    "show-missing": { type: "boolean" },
    json: { type: "boolean" },
    help: { type: "boolean" },
  } });
  if (values.help) {
    console.log("bun upstream-presence.ts [--family ID] [--show-missing] [--json]");
  } else {
    const summary = await auditUpstreamPresence(values.family);
    if (values.json) {
      console.log(JSON.stringify(summary, null, 2));
    } else {
      const { baseline, target, rust, targetNativeCore, boundaryPasses, wasmFixtures, embeddedTests, targetSelectors, scope } = summary;
      console.log(`Upstream fixture presence · baseline ${baseline.slice(0, 12)} · target ${target.slice(0, 12)}`);
      console.log(`Full census · ${rust.passed} Rust passes · ${rust.failed} failed · ${rust.ignored} ignored · ${boundaryPasses} separate boundary passes`);
      if (targetNativeCore) {
        console.log(`Native core at target · ${targetNativeCore.passed}/${targetNativeCore.total} passed across ${targetNativeCore.suites} suites`);
      }
      console.log(`Separate denominators · ${wasmFixtures} Wasm fixtures · ${embeddedTests} embedded tests · ${targetSelectors} target-delta selectors`);
      console.log(`Scope · ${scope.auditedRustSelectors} audited Rust selectors · ${scope.unauditedRustPasses} baseline Rust passes unaudited · ${scope.outsideSemanticSlice} outside semantic slice`);
      console.log("Input readiness checks manifest and fixture files. A saved run or comparison can come from an exact stage variant.");
      for (const report of summary.families) {
        console.log(`${report.id}  ${report.present}/${report.denominator} declared · ${report.inputReady} inputs ready · ${report.unavailable} declared unavailable · ${report.savedRun} saved runs · ${report.compared} compared · ${report.agreed} agreed`);
        if ("variantCounts" in report) {
          const { denominator, current, compatibility, canonical, nativeOnly, archivedAgreed } = report.variantCounts;
          console.log(`  ${denominator} assertion variants · ${current.agreed} saved current agreement · ${compatibility.agreed} compatibility agreement · ${canonical.agreed} canonical agreement · ${nativeOnly} native-only registrations · ${archivedAgreed} archive agreement`);
        }
        if ("mappedVariantCounts" in report) {
          const { denominator, partialCompared, nativeOnly } = report.mappedVariantCounts;
          console.log(`  ${denominator} mapped variants · ${partialCompared} with partial saved comparisons · ${nativeOnly} native-only registrations · ${report.excluded} outside semantic slice`);
        }
        if (values["show-missing"]) {
          for (const row of report.rows.filter((case_) => !case_.inputReady || !case_.agreed || case_.missingInputs.length)) {
            const detail = row.missingInputs.length ?
              row.missingInputs.map((path) => `missing ${relative(repository, path)}`).join(" · ") :
              row.reason ?? (row.compared ? "saved comparison differs" : "no linked saved comparison");
            console.log(`  ${row.selector}  ${detail}`);
            if ("variants" in row) {
              for (const { id, assets, compared } of row.variants) {
                const details = assets.filter((asset) => !compared || asset.missingInputs.length);
                if (!details.length) continue;
                console.log(`    ${id}`);
                for (const asset of details) {
                  console.log(`      ${asset.kind} · ${asset.corpus}/${asset.program} · ${asset.reason ?? "inputs ready"}`);
                }
              }
            }
            if ("mappedVariants" in row) {
              for (const variant of row.mappedVariants) {
                const partial = variant.witnesses.filter(({ complete, compared }) => !complete && compared);
                if (!variant.present || variant.missingInputs.length || partial.length) {
                  console.log(`    ${variant.program}  ${partial.length ?
                    partial.map(({ observation }) => observation).join(" · ") : variant.reason ?? variant.mode}`);
                }
              }
            }
          }
        }
      }
      for (const report of summary.artifactFamilies) {
        console.log(`${report.id}  ${report.present}/${report.denominator} baseline entries declared · ${report.inputReady} baseline input sets ready · ${report.runnable} independent stages input-ready · ${report.savedRun} saved KRS runs · ${report.compared} compared · ${report.agreed} agreed`);
        console.log(`  ${report.snapshotOrParkedOnly} with only native snapshots or parked emitter entries · ${report.nativeSnapshotSaved} with saved native snapshots · ${report.parkedEmitter} with parked emitter entries`);
        for (const stage of report.stages.filter(({ mode }) => mode === "independent")) {
          console.log(`  ${stage.name}  ${stage.present} declared · ${stage.inputReady} inputs ready · ${stage.compared} compared · ${stage.agreed} agreed`);
        }
        if (values["show-missing"]) {
          for (const { fixture, test, stages } of report.rows) {
            const missing = [...new Set(stages.flatMap(({ missingInputs }) => missingInputs))];
            const independent = stages.some(({ runnable }) => runnable);
            if (independent && !missing.length && stages.some(({ agreed }) => agreed)) continue;
            console.log(`  ${fixture}${test ? `#${test}` : ""}  ${[
              ...(!independent ? ["no input-ready independent stage"] : []),
              ...(!stages.some(({ compared }) => compared) ? ["no linked saved comparison"] : []),
              ...missing.map((path) => `missing ${relative(repository, path)}`),
            ].join(" · ")}`);
          }
        }
      }
      for (const report of summary.referenceFamilies) {
        console.log(`${report.id} ${report.revision.slice(0, 12)}  ${report.denominator} selectors · ${report.present} KINK registered · ${report.inputReady} linked inputs ready · ${report.savedRun} linked saved runs · ${report.compared} scope comparisons · ${report.agreed} agreed · ${report.krsVerified} KRS scope verified`);
        console.log(`  ${report.nativePassed} exact native pass receipts · ${report.nativeCiRegistered} native CI-only registrations`);
        if (values["show-missing"]) {
          for (const row of report.rows.filter(({ krsVerified, inputReady }) => !krsVerified || !inputReady)) {
            console.log(`  ${row.source}::${row.selector}  ${row.disposition} · ${row.observation}`);
            for (const link of row.links.filter(({ agreed, inputReady }) => !agreed || !inputReady)) {
              console.log(`    ${link.corpus}:${link.program} · ${link.reason ?? "saved agreement missing"}`);
              for (const input of link.missingInputs) console.log(`      missing ${relative(repository, input)}`);
            }
          }
        }
      }
      for (const { corpus, reason } of summary.savedEvidenceIssues) console.log(`Saved evidence unavailable for ${corpus} · ${reason}`);
    }
  }
}
