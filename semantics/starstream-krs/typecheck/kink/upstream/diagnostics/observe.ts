import { basename, join } from "node:path";
import { readToml } from "../../../../kink-evidence.ts";

type Request = {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
type Migration = {
  mapping: {
    native_source: string;
    native_module?: string;
    corpus?: string;
    cases: { test: string; expected?: string; codes?: string[] }[];
  }[];
};

const directory = import.meta.dir;
const upstream = "typecheck/kink/upstream";
const module = "typecheck::tests";
const nativeSource = "starstream-compiler/src/typecheck/tests.rs";

async function observe(raw: string) {
  const { protocol, inputs: { source, entry_path: entryPath } } = JSON.parse(raw) as Request;
  const test = basename(entryPath, ".star");
  if (protocol !== "kink-implementation/6" || entryPath !== `${test}.star`) {
    throw new Error("Expected the original typechecker source by case name");
  }
  const selector = `${module}::${test}`;
  const [original, migration] = await Promise.all([
    readToml<{ program: { id: string; text: string }[] }>(join(directory, "../FLOW.toml")),
    readToml<Migration>(join(directory, "../../../../docs/kink-upstream-migration.toml")),
  ]);
  const fixture = original.program.find(({ id }) => id === selector);
  if (!fixture || Buffer.from(fixture.text).toString("hex") !== source.$hex) {
    throw new Error(`${selector} must use the exact pinned source bytes`);
  }
  const record = migration.mapping.find((row) =>
    row.native_source === nativeSource && row.native_module === module && row.corpus === upstream)
    ?.cases.find((row) => row.test === test);
  if (record?.expected !== "type-rejected" || record.codes?.length !== 1) {
    throw new Error(`${selector} must record a single original type diagnostic family`);
  }
  const expected = `type:${record.codes[0]}`;
  const observer = join(directory, "../../../diagnostics-kink/parity/observe.ts");
  const result = Bun.spawnSync([process.execPath, observer, ...Bun.argv.slice(2)], {
    stdin: Buffer.from(raw), stdout: "pipe", stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  const answer = JSON.parse(result.stdout.toString()) as {
    end: string;
    cells?: { diagnostic: string };
    reason?: string;
  };
  if (answer.end !== "final" || answer.cells?.diagnostic !== expected) {
    throw new Error(`${selector} expected ${expected}, received ${answer.cells?.diagnostic ?? answer.reason ?? answer.end}`);
  }
  return answer;
}

try {
  console.log(JSON.stringify(await observe(await Bun.stdin.text())));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
