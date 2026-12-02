import { resolve } from "node:path";

export const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const sourceTest = "starstream-proving-runtime/tests/coordinator_calls.rs";
const sourceDirectory = "starstream-proving-runtime/tests/fixtures/coordinator_calls";
const files = ["effect_leaf", "effect_main", "leaf", "main", "middle", "poke", "poke_main"]
  .map((name) => `${name}.star`);

export type Invocation = { entry: string; name: string; arguments: number[] };
type CohortCase = { id: string; selector: string; invocations: Invocation[] };
export const cases: CohortCase[] = [
  {
    id: "repeated-nested-calls",
    selector: "nested_and_repeated_calls_have_separate_traces_and_match_boundaries",
    invocations: [{ entry: "main.star", name: "main", arguments: [] }],
  },
  {
    id: "same-script-identity",
    selector: "a_script_has_one_identity_as_entry_and_as_callee",
    invocations: [
      { entry: "poke.star", name: "poke", arguments: [3] },
      { entry: "poke_main.star", name: "poke_main", arguments: [] },
    ],
  },
  {
    id: "handler-calls-script",
    selector: "caller_effect_handler_can_invoke_another_script",
    invocations: [{ entry: "effect_main.star", name: "effect_main", arguments: [] }],
  },
];

export function readFixtures() {
  const repository = resolve(import.meta.dir, "../../../../..");
  return new Map(files.map((name) => {
    const original = Bun.spawnSync(["git", "show", `${revision}:${sourceDirectory}/${name}`], { cwd: repository });
    if (original.exitCode !== 0) throw new Error(original.stderr.toString());
    return [name, original.stdout];
  }));
}

export function fixtureDigest(files: Map<string, Buffer>) {
  const bytes = JSON.stringify([...files].sort(([a], [b]) => a.localeCompare(b))
    .map(([name, content]) => [name, content.toString("hex")]));
  return new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
}

export function componentExport(name: string) {
  // The pinned workspace uses lowercase identifiers with optional underscores.
  if (!/^[a-z]+(?:_[a-z]+)*$/.test(name)) throw new Error(`Unexpected coordinator name ${name}`);
  return name.replaceAll("_", "-");
}
