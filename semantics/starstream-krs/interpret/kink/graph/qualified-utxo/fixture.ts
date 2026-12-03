import assert from "node:assert/strict";
import { join, resolve } from "node:path";

export const packageDirectory = Bun.env.STARSTREAM_KRS_DIR
  ? resolve(Bun.env.STARSTREAM_KRS_DIR)
  : resolve(import.meta.dir, "../../../..");
export const repository = resolve(packageDirectory, "../..");
export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const entry = "main.star";
export const testName = "Call a public method on an imported UTXO";

export const variants = {
  named: { providers: { "counter.star": "counter.star" }, owners: ["counter.star"] },
  namespace: { providers: { "counter.star": "counter.star" }, owners: ["counter.star"] },
  parameterized: { providers: { "counter.star": "counter-parameterized.star" }, owners: ["counter.star"] },
  "two-owners": { providers: { "counter.star": "counter.star", "south.star": "south.star" },
    owners: ["counter.star", "south.star"] },
} as const;
export type Variant = keyof typeof variants;
const bytes = (file: string) => Bun.file(join(import.meta.dir, "fixtures", file)).bytes();
const wire = (value: Uint8Array) => ({ $hex: value.toHex() });

export async function fixtureInputs(variant: Variant) {
  const inputs = variants[variant];
  const providers = Object.entries(inputs.providers);
  return {
    entry_path: entry,
    source: wire(await bytes(variant + ".star")),
    fixture_paths: providers.map(([path]) => path),
    fixture_sources: await Promise.all(providers.map(async ([, file]) => wire(await bytes(file)))),
    workspace: true,
  };
}

export async function verifyFixtures() {
  const upstream = "starstream-to-wasm/tests/multifile/public_utxo";
  for (const [file, original] of [["named.star", "main.star"], ["counter.star", "counter.star"]]) {
    const blob = Bun.spawnSync(["git", "show", `${pin}:${upstream}/${original}`], { cwd: repository });
    assert.equal(blob.exitCode, 0, blob.stderr.toString());
    assert.deepEqual(Buffer.from(await bytes(file)), blob.stdout);
  }
  const source = await bytes("named.star");
  const qualified = new TextDecoder().decode(source)
    .replace("import { Counter }", "import Resources")
    .replace("    Counter::new()", "    Resources::Counter::new()");
  assert.deepEqual(await bytes("namespace.star"), new TextEncoder().encode(qualified));
}
