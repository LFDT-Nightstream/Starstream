import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { readToml } from "../../../../kink-evidence.ts";
import { packageDirectory, parseExactJson } from "../../../../krs-run.ts";

type Fixture = { id: string; inputs: { source: { $file: string }; entry_path: string } };
const definition = { package: "starstream-typecheck", facet: "main" };

async function krs(command: string, options: string[], source?: Buffer) {
  const child = Bun.spawn([
    Bun.env.KRS ?? "krs", command, "--package", definition.package, "--definition", definition.facet, ...options,
  ], { cwd: packageDirectory, stdin: source ?? "ignore", stdout: "pipe", stderr: "pipe" });
  const [raw, errors, exit] = await Promise.all([
    new Response(child.stdout).text(), new Response(child.stderr).text(), child.exited,
  ]);
  if (exit !== 0) throw new Error(`krs ${command} ended with ${exit}\n${errors}`);
  return raw;
}

async function definitionIdentity() {
  const work = await mkdtemp(join(tmpdir(), "starstream-checked-facts-definition-"));
  try {
    const manifest = await readToml<{ dependencies: { k: { rev: string } } }>(join(packageDirectory, "typecheck/Cargo.toml"));
    await krs("emit-k", ["--output", work]);
    const contents = await Bun.file(join(work, "definition.k")).arrayBuffer();
    return { ...definition, sha256: new Bun.CryptoHasher("sha256").update(contents).digest("hex"),
      facade_revision: manifest.dependencies.k.rev };
  } finally {
    await rm(work, { recursive: true, force: true });
  }
}

async function prepare(directory: string, fixture: Fixture, identity: Awaited<ReturnType<typeof definitionIdentity>>) {
  const { source, entry_path: entry } = fixture.inputs;
  const file = join(directory, source.$file);
  const sourceBytes = Buffer.from(await Bun.file(file).arrayBuffer());
  const raw = await krs("run", ["--output", "end", "-"], sourceBytes);
  const end = parseExactJson(raw) as { class: string; reason?: string; cells?: { typed_program?: unknown } };
  if (end.class !== "finished" || end.cells?.typed_program === undefined) {
    throw new Error(`${fixture.id} did not publish a checked program (${end.reason ?? end.class})`);
  }
  const digest = new Bun.CryptoHasher("sha256").update(sourceBytes).digest("hex");
  return { file: `${entry}.json`, receipt: {
    source_sha256: digest, definition: identity, checked_program: end.cells.typed_program,
  } };
}

export async function prepareCorpus(directory: string) {
  const { program } = await readToml<{ program: Fixture[] }>(join(directory, "FLOW.toml"));
  if (!program.length) throw new Error("Expected at least one checked-facts fixture");
  const identity = await definitionIdentity();
  // Let the first run warm the shared checker before starting two case processes at a time.
  const receipts = [await prepare(directory, program[0], identity)];
  for (let index = 1; index < program.length; index += 2) {
    receipts.push(...await Promise.all(program.slice(index, index + 2).map((fixture) => prepare(directory, fixture, identity))));
  }

  const generated = join(directory, "generated");
  await mkdir(generated, { recursive: true });
  for (const { file, receipt } of receipts) {
    await Bun.write(join(generated, file), JSON.stringify(receipt) + "\n");
  }
  console.log(`Prepared ${receipts.length} checked program artifacts (${identity.sha256})`);
}
