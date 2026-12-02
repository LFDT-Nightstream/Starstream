import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { parseArgs } from "node:util";
import { runDefinition } from "../krs-run";
import { checkedProgram } from "../typecheck/run";

const wasmTools = Bun.env.WASM_TOOLS ?? "wasm-tools";

export async function buildComponent(program: unknown, checked: boolean, output: string) {
  const emitted = runDefinition("starstream-emit-wasm", "emit", "--input", `PGM=${JSON.stringify(program)}`,
    "--input", `CHECK_OVERFLOWS=${checked}`);
  const { wat, wit } = emitted.cells;
  if (emitted.class !== "finished" || typeof wat !== "string" || typeof wit !== "string") {
    throw new Error("Expected a core Wasm module and WIT world");
  }

  const temp = await mkdtemp(join(tmpdir(), "starstream-component-"));
  try {
    const watFile = join(temp, "script.wat");
    const witFile = join(temp, "script.wit");
    const core = join(temp, "core.wasm");
    const component = join(temp, "component.wasm");
    await Promise.all([Bun.write(watFile, wat), Bun.write(witFile, wit)]);
    for (const command of [
      ["component", "embed", witFile, watFile, "-o", core],
      ["component", "new", core, "-o", component],
      ["validate", component],
    ]) {
      const result = Bun.spawnSync([wasmTools, ...command], { stdout: "pipe", stderr: "pipe" });
      if (result.exitCode !== 0) throw new Error(result.stderr.toString());
    }
    await Bun.write(output, Bun.file(component));
  } finally {
    await rm(temp, { recursive: true, force: true });
  }
}

if (import.meta.main) {
  const { values, positionals } = parseArgs({
    args: Bun.argv.slice(2),
    allowPositionals: true,
    options: {
      output: { type: "string", short: "o" },
      "wrap-overflows": { type: "boolean", default: false },
    },
  });
  if (positionals.length !== 1 || values.output === undefined) {
    throw new Error("Usage: bun emit-wasm/build.ts <source.star> -o <component.wasm> [--wrap-overflows]");
  }
  await buildComponent(checkedProgram(positionals[0]), !values["wrap-overflows"], values.output);
}
