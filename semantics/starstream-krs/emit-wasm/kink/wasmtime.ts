import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { emitComponent } from "../build";

export async function withEmittedComponent<T>(
  artifact: unknown, checked: boolean, entry: string | undefined,
  observe: (component: string) => T | Promise<T>,
): Promise<T> {
  const directory = await mkdtemp(join(tmpdir(), "starstream-emitted-"));
  try {
    const emitted = await emitComponent(artifact, checked, entry);
    const core = await WebAssembly.compile(emitted.coreModule);
    if (WebAssembly.Module.customSections(core, "component-type").length === 0) {
      throw new Error("The emitted core module is missing its component interface annotation");
    }
    const component = join(directory, "contract.wasm");
    await Bun.write(component, emitted.component);
    return await observe(component);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

export function invokeComponent(component: string, exportName: string, args: unknown[]) {
  const invocation = `${exportName.replaceAll("_", "-")}(${args.map((arg) => JSON.stringify(arg)).join(", ")})`;
  const result = Bun.spawnSync([Bun.env.WASMTIME ?? "wasmtime", "run", "--invoke", invocation, component], {
    stdout: "pipe",
    stderr: "pipe",
  });
  if (result.exitCode === 0) return { outcome: "completed" as const, value: result.stdout.toString().trim() };
  const error = result.stderr.toString();
  if (error.includes("wasm trap:")) return { outcome: "trap" as const };
  throw new Error(error);
}
