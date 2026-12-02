import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { cases, componentExport, fixtureDigest, readFixtures, revision, sourceTest, type Invocation } from "./fixtures";
import { project, type CheckedGraph, type GuestEnd } from "./project";

type Bytes = { $hex: string };
type Inputs = { source: Bytes; entry_path: string; fixture_paths: string[]; fixture_sources: Bytes[]; workspace: boolean };
type Receipt = {
  pinned_revision: string;
  source_test: string;
  workspace_source_sha256: string;
  definitions: { package: string; facet: string; sha256: string }[];
  checked: CheckedGraph;
  captures: { id: string; selector: string; invocations: Invocation[]; guest: GuestEnd[] }[];
};

function decode(value: Bytes) {
  if (!/^(?:[0-9a-f]{2})+$/i.test(value.$hex)) throw new Error("Invalid workspace bytes");
  return Buffer.from(value.$hex, "hex");
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
const fixture = cases.find(({ invocations }) => invocations[0].entry === inputs.entry_path);
if (protocol !== "kink-implementation/6" || !fixture || inputs.workspace !== true ||
    inputs.fixture_paths.length !== inputs.fixture_sources.length) throw new Error("Unexpected coordinator fixture request");
const sources = new Map([[inputs.entry_path, decode(inputs.source)]]);
for (const [index, name] of inputs.fixture_paths.entries()) {
  if (sources.has(name)) throw new Error(`Duplicate coordinator workspace path ${name}`);
  sources.set(name, decode(inputs.fixture_sources[index]));
}
const digest = fixtureDigest(sources);
if (digest !== fixtureDigest(readFixtures())) throw new Error("Workspace differs from the pinned native source");

if (Bun.argv[2] === "--native") {
  const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
    join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
  const invocations = fixture.invocations.map(({ entry, name, arguments: args }) =>
    ({ entry, export: componentExport(name), arguments: args }));
  const captured = Bun.spawnSync([oracle, "--coordinator-calls"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: { ...inputs, invocations } })),
    stdout: "pipe", stderr: "pipe",
  });
  if (captured.exitCode !== 0) throw new Error(captured.stderr.toString());
  await Bun.write(Bun.stdout, captured.stdout);
} else {
  const receipt = parseExactJson(await Bun.file(join(import.meta.dir, "generated", "workspace.json")).text()) as Receipt;
  const captured = receipt.captures.find(({ id }) => id === fixture.id);
  if (receipt.pinned_revision !== revision || receipt.source_test !== sourceTest ||
      receipt.workspace_source_sha256 !== digest || captured?.selector !== fixture.selector ||
      !isDeepStrictEqual(captured.invocations, fixture.invocations) ||
      captured.guest.length !== fixture.invocations.length) throw new Error("Stale coordinator workspace receipt");
  const facets = receipt.definitions.map(({ package: name, facet, sha256 }) => {
    if (!/^[0-9a-f]{64}$/.test(sha256)) throw new Error("Invalid receipt definition digest");
    return `${name}:${facet}`;
  });
  if (facets.join(",") !== "starstream-syntax:parse,starstream-typecheck:graph,starstream-interpret:run") {
    throw new Error("Incomplete coordinator workspace definition receipt");
  }
  const runs = captured.guest.map((guest, index) => project(receipt.checked, captured.invocations[index], guest));
  if (fixture.id === "same-script-identity") {
    const [direct, imported] = runs;
    if (direct.Run.instances.length !== 1 || imported.Run.instances.length !== 2 ||
        !isDeepStrictEqual(direct.Run.instances[0], imported.Run.instances[1])) {
      throw new Error("The KRS callee trace differed from the direct entry trace");
    }
  }
  console.log(JSON.stringify({ end: "final", cells: { runs }, readings: [] }));
}
