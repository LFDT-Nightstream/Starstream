import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { parseArgs } from "node:util";
import { digest, encodeDigest } from "../../../starstream-js/src/digest";
import { packageDirectory, parseExactJson, runDefinition } from "../krs-run";
import { loadWorkspaceGraph } from "../syntax/module-graph";
import { checkedProgram, elaborateGraph } from "../typecheck/run";

const defaultPackager = join(packageDirectory, "target/debug/starstream-package-component");
let packager: Promise<string> | undefined;

async function resolvePackager() {
  if (Bun.env.STARSTREAM_COMPONENT_PACKAGER) return Bun.env.STARSTREAM_COMPONENT_PACKAGER;
  if (!(await Bun.file(defaultPackager).exists())) {
    const build = Bun.spawn(["cargo", "build", "--locked", "-p", "starstream-emit-wasm", "--features",
      "component-tools", "--bin", "starstream-package-component"], {
      cwd: packageDirectory, stdout: "ignore", stderr: "inherit",
    });
    if (await build.exited !== 0) throw new Error("Could not build the Starstream component packager");
  }
  return defaultPackager;
}

async function packageComponent(wat: string, wit: string) {
  const temp = await mkdtemp(join(tmpdir(), "starstream-component-"));
  try {
    const watFile = join(temp, "script.wat");
    const witFile = join(temp, "script.wit");
    const core = join(temp, "core.wasm");
    const component = join(temp, "component.wasm");
    await Promise.all([Bun.write(watFile, wat), Bun.write(witFile, wit)]);
    const executable = await (packager ??= resolvePackager());
    const result = Bun.spawnSync([executable, watFile, witFile, core, component], { stdout: "pipe", stderr: "pipe" });
    if (result.exitCode !== 0) throw new Error(result.stderr.toString());
    const [coreModule, componentBytes] = await Promise.all([
      Bun.file(core).arrayBuffer(),
      Bun.file(component).arrayBuffer(),
    ]);
    return { coreModule, component: componentBytes, wit, digest: encodeDigest(await digest(new Uint8Array(componentBytes))) };
  } finally {
    await rm(temp, { recursive: true, force: true });
  }
}

type PackagedComponent = Awaited<ReturnType<typeof packageComponent>>;

export async function emitComponent(program: unknown, checked: boolean, entry?: string) {
  const artifacts = new Map<string | undefined, PackagedComponent>();
  const assembling = new Set<string | undefined>();
  const artifactInput = `PGM=${JSON.stringify(program)}`;

  function lower(selected: string | undefined) {
    const arguments_ = ["--input", artifactInput, "--input", `CHECK_OVERFLOWS=${checked}`];
    if (selected !== undefined) arguments_.push("--input", `ENTRY=${JSON.stringify(selected)}`);
    const digests = [...artifacts].flatMap(([id, artifact]) => id === undefined ? [] : [
      [{ $string: id }, { $string: artifact.digest }],
    ]);
    if (digests.length) arguments_.push("--input", `DIGESTS=${JSON.stringify({ $map: digests })}`);
    return runDefinition("starstream-emit-wasm", "emit", ...arguments_);
  }

  async function assemble(selected: string | undefined): Promise<PackagedComponent> {
    const prior = artifacts.get(selected);
    if (prior) return prior;
    if (assembling.has(selected)) throw new Error(`Cyclic component dependency at ${selected}`);
    assembling.add(selected);
    let emitted = lower(selected);
    if (emitted.reason === "link-digests-required") {
      const { dependencies } = emitted.cells;
      if (!Array.isArray(dependencies) || !dependencies.length || dependencies.some((id) => typeof id !== "string")) {
        throw new Error("Invalid component dependency request from the emitter");
      }
      for (const dependency of dependencies) await assemble(dependency);
      emitted = lower(selected);
    }
    const { wat, wit } = emitted.cells;
    if (emitted.class !== "finished" || typeof wat !== "string" || typeof wit !== "string") {
      throw new Error(`Emission did not produce core Wasm and WIT for ${selected ?? "the selected contract"} (${emitted.reason ?? emitted.class})`);
    }
    const packaged = await packageComponent(wat, wit);
    assembling.delete(selected);
    artifacts.set(selected, packaged);
    return packaged;
  }

  const packaged = await assemble(entry);
  const dependencies = [...artifacts].flatMap(([module, artifact]) => module !== undefined && module !== entry
    ? [{ module, ...artifact }]
    : []);
  return { ...packaged, dependencies };
}

export async function buildComponent(program: unknown, checked: boolean, output: string, entry?: string, links?: string) {
  const { component, dependencies } = await emitComponent(program, checked, entry);
  if (dependencies.length && links === undefined) throw new Error("Supply --links <directory> for dependencies of this component");
  if (links !== undefined && dependencies.length) {
    await mkdir(links, { recursive: true });
    await Promise.all(dependencies.map(({ digest, component }) => Bun.write(join(links, `${digest}.wasm`), component)));
  }
  await Bun.write(output, component);
}

if (import.meta.main) {
  const { values, positionals } = parseArgs({
    args: Bun.argv.slice(2),
    allowPositionals: true,
    options: {
      output: { type: "string", short: "o" },
      "wrap-overflows": { type: "boolean", default: false },
      workspace: { type: "boolean", default: false },
      entry: { type: "string" },
      wit: { type: "string" },
      links: { type: "string" },
    },
  });
  if (positionals.length !== 1 || values.output === undefined || (!values.workspace && values.entry !== undefined)) {
    throw new Error("Usage: bun emit-wasm/build.ts <source.star> | --workspace <directory> [--entry <module.star>] -o <component.wasm> [--links <directory>] [--wit <catalog.json>] [--wrap-overflows]");
  }
  const catalog = values.wit === undefined ? undefined : parseExactJson(await Bun.file(values.wit).text());
  const program = values.workspace
    ? elaborateGraph(loadWorkspaceGraph(positionals[0]), catalog)
    : checkedProgram(positionals[0], catalog);
  await buildComponent(program, !values["wrap-overflows"], values.output, values.entry, values.links);
}
