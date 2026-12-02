import { deepStrictEqual, strictEqual } from "node:assert";
import { join, resolve } from "node:path";
import { interpretProgram, invokeExport } from "../../../interpret/run";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { componentEventName, eventIdentity, type EventDeclaration } from "../../../typed-ast/event";
import { guestOutcome, type ByteString } from "../handoffs/guest-transaction";
import { assertU64TokenEvent, nativeOracle as hostTokenOracle } from "../../../interpret/kink/token-host-mint/fixture";

type Input = { source: ByteString; entry_path: string } &
  ({ test_name: string } | { script_name: string });
type Test = { Test?: { description: "Anonymous" | { Named: { value: string } } } };
type CheckedModule = { id: string; program: { Definitions: { definitions: Test[] } } };
type CheckedGraph = { Modules: { modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };
type GuestEmission = {
  Emit: {
    process: { Token?: { id: number } };
    declaration: EventDeclaration;
    values: unknown[];
  };
};

function event(name: string, values: unknown[]) {
  if (values.length !== 1) throw new Error(`Expected one count for event ${name}`);
  return { Event: { name, values } };
}

type NativeEvent = { abi: string; name: string; values: unknown[] };

function observeNative(inputs: Input, qualified: boolean) {
  if (qualified) {
    const executable = Bun.env.STARSTREAM_NATIVE_HOST_TOKEN_MINT_ORACLE ?? hostTokenOracle;
    const run = Bun.spawnSync([executable, "--script"], {
      stdin: Buffer.from(inputs.source.$hex, "hex"), stdout: "pipe", stderr: "pipe",
    });
    if (run.exitCode !== 0) throw new Error(run.stderr.toString().trim());
    const response = parseExactJson(run.stdout.toString()) as { outcome: string; events?: NativeEvent[] };
    strictEqual(response.outcome, "returned");
    strictEqual(response.events?.length, 4);
    return { outcome: response.outcome, events: response.events };
  }
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ??
    join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--embedded-test"], {
    stdin: Buffer.from(JSON.stringify({ protocol: "kink-implementation/6", inputs: { ...inputs, scalar_events: true } })),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  const { cells } = parseExactJson(result.stdout.toString()) as {
    cells: { outcome: string; error?: string; scalar_events?: NativeEvent[] };
  };
  if (cells.outcome !== "returned" || !cells.scalar_events) {
    throw new Error(`Native invocation: ${cells.error ?? cells.outcome}`);
  }
  const events = cells.scalar_events.map(({ name, values }) => event(name, values));
  return { outcome: cells.outcome, events };
}

function testIndex(artifact: CheckedGraph, entry: string, name: string) {
  const checkedModule = artifact.Modules.modules.map((term) => "Module" in term ? term.Module : term.Linked)
    .find(({ id }) => id === entry);
  const tests = checkedModule?.program.Definitions.definitions.filter(({ Test }) => Test !== undefined);
  const index = tests?.findIndex(({ Test }) => {
    const label = Test?.description;
    return label !== undefined && label !== "Anonymous" && label.Named.value === name;
  });
  if (index === undefined || index < 0) throw new Error(`No checked test named ${name} in ${entry}`);
  return index;
}

async function observeKrs(input: Input, qualified: boolean) {
  const { source, entry_path } = input;
  const graph = await loadFixtureGraph({ source, entry_path, workspace: false, fixture_paths: [], fixture_sources: [] });
  const artifact = elaborateGraph(graph) as CheckedGraph;
  const end = "test_name" in input
    ? interpretProgram(artifact,
      [{ RunTest: { module: entry_path, index: testIndex(artifact, entry_path, input.test_name) } }], entry_path)
    : invokeExport(artifact, { contract: entry_path, name: input.script_name, arguments: [] });
  const outcome = guestOutcome(end);
  if (end.class !== "finished" || !("Returned" in outcome)) {
    throw new Error(`KRS invocation: ${end.reason ?? end.class} ${JSON.stringify(outcome)}`);
  }
  const guest = end.cells.guest as { k: unknown; effect_scopes: unknown[]; trace: { application_events: GuestEmission[] } };
  if (qualified) {
    deepStrictEqual(outcome.Returned, { ty: "Unit", value: "Unit", resources: {} });
    strictEqual(end.cells.outcome, "completed");
    deepStrictEqual(end.cells.invocations, []);
    deepStrictEqual(guest.k, { $seq: [] });
    deepStrictEqual(guest.effect_scopes, []);
  }
  return {
    outcome: "returned",
    events: guest.trace.application_events.map(({ Emit: { process, declaration, values } }) => {
      const { module, name } = eventIdentity(declaration);
      if (module !== entry_path) {
        throw new Error(`Expected a local event declaration, got ${name}`);
      }
      if ("test_name" in input && process.Token === undefined) {
        throw new Error(`Expected a token-local callback event, got ${name}`);
      }
      if (qualified) {
        assertU64TokenEvent(artifact, declaration);
        strictEqual(values.length, 1);
        return { ...componentEventName(declaration), values };
      }
      // The source event names in these cases are single words, lowered to lowercase by the component.
      return event(name.toLowerCase(), values);
    }),
  };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
const qualified = Bun.argv.includes("--event-identity");
const input = qualified ? pinnedTokenScript(inputs) : inputs;
const observation = Bun.argv.includes("--native") ? observeNative(input, qualified) : await observeKrs(input, qualified);
const cells = qualified ? { diagnostic: JSON.stringify(observation) } : observation;
console.log(JSON.stringify({ end: "final", cells, readings: [] }));

function pinnedTokenScript(input: Input): Input {
  const entry = "token_mint_burn.star";
  const script = "call_token_mint";
  strictEqual(input.entry_path, entry);
  strictEqual("test_name" in input ? input.test_name : input.script_name, script);
  const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
  const original = Bun.spawnSync(["git", "show", `${revision}:starstream-to-wasm/tests/inputs/${entry}`],
    { cwd: resolve(packageDirectory, "../..") });
  if (original.exitCode !== 0) throw new Error(original.stderr.toString());
  deepStrictEqual(Buffer.from(input.source.$hex, "hex"), Buffer.from(original.stdout));
  return { source: input.source, entry_path: entry, script_name: script };
}
