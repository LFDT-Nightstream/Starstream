import { ok, strictEqual } from "node:assert/strict";
import { mkdir, mkdtemp } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { nativeFiles, nativeSource } from "../../native-revision";

export type RootWord = number | bigint;
export type NativeStep = {
  event: string;
  arguments?: RootWord[];
  constructor?: number[];
  effect?: number[];
  frame_id?: number;
  handled?: boolean;
  method?: number[];
  resource?: number;
  resource_ids?: number[];
  resources?: { handles: number[]; kinds: number };
  result?: RootWord[];
  script?: number[];
};

// The Quint model represents its Goldilocks words as signed integers.
// Wide Starstream roots arrive as exact integers and can cross the midpoint.
const fieldModulus = 0xffff_ffff_0000_0001n;
export function centeredWord(word: RootWord): bigint {
  ok(typeof word === "bigint" || Number.isSafeInteger(word), "Expected an exact root word");
  const value = BigInt(word);
  ok(value >= 0n && value < fieldModulus, "Expected a canonical Quint field word");
  return value > (fieldModulus - 1n) / 2n ? value - fieldModulus : value;
}

function invoke(repository: string, command: string[]) {
  const result = Bun.spawnSync(command, { cwd: repository, stdout: "pipe", stderr: "pipe" });
  strictEqual(result.exitCode, 0, result.stdout.toString() + result.stderr.toString());
  return result.stdout;
}

function uint(value?: number) {
  ok(value !== undefined && Number.isSafeInteger(value) && value >= 0);
  return value;
}

export function identity(words?: number[]) {
  ok(words?.length === 8);
  return [1, 0, 3, 2, 5, 4, 7, 6].map(index => {
    ok(uint(words[index]) <= 0xffff_ffff);
    return words[index].toString(16).padStart(8, "0");
  }).join("");
}

function root(words?: RootWord[]) {
  ok(words?.length === 4);
  return `List(${words.map(centeredWord).join(", ")})`;
}

export function qnt(step: NativeStep) {
  const { event, script, method, constructor, effect, arguments: args, resource, result, frame_id, handled, resource_ids, resources } = step;
  const names = (words?: number[]) => JSON.stringify(identity(words));
  const out = (value: string | number) => `{ value: ${value} }`;
  switch (event) {
    case "begin_execution":
      ok(resource_ids === undefined || (resource_ids.length === 4 && resource_ids.every(id => id === 0)), "Expected no entry resources");
      return `${event}(${names(script)}, ${root(args)})`;
    case "enter_call":
      ok(resources === undefined || (resources.kinds === 0 && resources.handles.length === 4 && resources.handles.every(handle => handle === 0)), "Expected no call resources");
      return `${event}(${names(method)}, ${root(args)})`;
    case "new_utxo": case "enter_constructor": return `${event}(${names(constructor)}, ${root(args)})`;
    case "register_method": return `${event}(${names(method)})`;
    case "receive_new_resource_handle": return `${event}(${out(uint(resource))})`;
    case "call_method": return `${event}(${uint(resource)}, ${names(method)}, ${root(args)})`;
    case "return": case "receive_call_result": case "resume_effect":
      return `${event}(${out(root(result))})`;
    case "push_effect_handler_frame": return `${event}(${uint(frame_id)})`;
    case "add_effect_handler": return `${event}(${names(effect)})`;
    case "raise_effect": return `${event}(${names(effect)}, ${root(args)})`;
    case "enter_effect_handler": return `${event}(${uint(frame_id)}, ${names(effect)}, ${root(args)})`;
    case "exit_effect_handler":
      strictEqual(typeof handled, "boolean");
      return `${event}(${handled}, ${out(root(result))})`;
    case "pop_effect_handler_frame": case "skip_effect_handler": return event;
    default: throw new Error(`Unexpected action in captured effect execution: ${event}`);
  }
}

export async function stageExecution(repository: string, revision: string, prefix: string, initial = "new_tx") {
  const cli = Bun.env.QUINT ?? join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");
  const quintManifest = JSON.parse(nativeSource(repository, revision, "starstream-interleaving-spec/package.json").toString());
  strictEqual(invoke(repository, [cli, "--version"]).toString().trim(), quintManifest.devDependencies["@informalsystems/quint"]);
  const evidence = await mkdtemp(join(tmpdir(), prefix));
  const spec = join(evidence, "spec");
  await mkdir(spec);
  const specPrefix = "starstream-interleaving-spec/spec/";
  const files = nativeFiles(repository, revision, specPrefix).filter((file) => file.endsWith(".qnt"));
  ok(files.length > 0, `No Quint specification at ${revision}`);
  for (const file of files) {
    const name = file.slice(specPrefix.length);
    ok(/^[a-z_]+\.qnt$/.test(name), file);
    await Bun.write(join(spec, name), nativeSource(repository, revision, file));
  }

  async function run<State>(name: string, actions: string[], expectRejection = false): Promise<State[]> {
    const path = join(spec, name.replaceAll("-", "_") + ".qnt");
    const file = join(evidence, name + "_{test}_{seq}.json");
    await Bun.write(path, `module replay_trace {
  import starstream.* from "./starstream"
  action init = { state' = ${initial} }
  run exact = init
${actions.map(action => `    .then(${action})`).join("\n")}
}
`);
    const result = Bun.spawnSync([cli, "test", path, "--main=replay_trace", "--match=^exact$",
      "--backend=typescript", `--out-itf=${file}`, "--verbosity=3"], { stdout: "pipe", stderr: "pipe" });
    await Bun.write(join(evidence, name + ".log"), Buffer.concat([result.stdout, result.stderr]));
    strictEqual(result.exitCode, 0, result.stdout.toString() + result.stderr.toString());
    const receipt = await Bun.file(file.replace("{test}", "exact").replace("{seq}", "0")).json();
    const states = receipt.states.map(({ state }: { state?: State }) => state) as (State | undefined)[];
    if (expectRejection) strictEqual(states.pop(), undefined, "A rejected action must have no successor state");
    return states.map(state => {
      ok(state !== undefined, "Expected a concrete replay state");
      return state;
    });
  }
  return { evidence, run };
}
