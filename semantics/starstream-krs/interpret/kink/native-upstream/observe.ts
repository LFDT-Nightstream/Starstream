// Run one original Rust harness test, preserving all assertions in its checked-in function.
import { isAbsolute, join, resolve } from "node:path";

type Request = {
  protocol: string;
  inputs: { test_suite?: string; test_name?: string };
};
type Binary = { path: string; allow_ignored?: boolean };
type Binaries = { revision: string; binaries: Record<string, Binary> };

const repository = resolve(import.meta.dir, "../../../../..");
const request = await Bun.stdin.json() as Request;
const { test_suite: suite, test_name: name } = request.inputs;
if (request.protocol !== "kink-implementation/6" ||
  !suite || !/^[a-z0-9-]+\/[a-z0-9_]+$/.test(suite) ||
  !name || !/^[a-z][a-z0-9_:]*$/.test(name)) {
  throw new Error("Expected a KINK request for one named Starstream native test");
}

function answer(value: object) {
  console.log(JSON.stringify({ ...value, readings: [] }));
}

const manifestPath = Bun.env.STARSTREAM_NATIVE_TEST_BINARIES;
const manifest = manifestPath ? await Bun.file(manifestPath).json() as Binaries : undefined;
const { baseline } = Bun.TOML.parse(await Bun.file(
  join(import.meta.dir, "../../../docs/kink-upstream-migration.toml"),
).text()) as { baseline: string };
if (manifest && manifest.revision !== baseline) {
  throw new Error(`Native test binary manifest must declare baseline ${baseline}`);
}
const binary = manifest && Object.hasOwn(manifest.binaries, suite) ? manifest.binaries[suite] : undefined;
if (!binary) {
  answer({ end: "could-not-apply", reason: `No native test binary configured for ${suite}` });
} else {
  if (!isAbsolute(binary.path)) throw new Error(`Native test binary for ${suite} must have an absolute path`);
  const result = Bun.spawnSync([
    binary.path, "--exact", name, "--color", "never",
    ...(binary.allow_ignored ? ["--include-ignored"] : []),
  ], {
    cwd: join(repository, suite.split("/")[0]),
    stdout: "pipe",
    stderr: "pipe",
  });
  const output = result.stdout.toString();
  const verdict = output.split("\n")
    .find((line) => line.startsWith(`test ${name} ... `))
    ?.slice(`test ${name} ... `.length);
  if (!verdict || verdict.startsWith("ignored")) {
    answer({ end: "could-not-apply", reason: `Harness did not execute ${suite}::${name}` });
  } else if (result.exitCode === 0 && verdict === "ok" && /^running 1 test$/m.test(output)) {
    answer({ end: "final", cells: { assertions: "passed" } });
  } else {
    answer({
      end: "rejected",
      message: [output, result.stderr.toString()].filter(Boolean).join("\n").trim(),
    });
  }
}
