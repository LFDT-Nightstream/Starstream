import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { runDefinition } from "../../../../../krs-run";
import { canonicalJson, checkedSourceFacts } from "../observe";

type Input = { entry_path: string; source: { $hex: string } };
type Source = { entry: string; sha256: string };
const pins = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "SOURCES.toml")).text()) as {
  starstream: string;
  case: Source[];
};
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
const fixture = pins.case.find(({ entry }) => entry === inputs.entry_path);
const hash = (bytes: Uint8Array) => Bun.CryptoHasher.hash("sha256", bytes, "hex");
const source = Buffer.from(inputs.source.$hex, "hex");
if (protocol !== "kink-implementation/6" || !fixture || !/^[\w-]+\.star$/.test(fixture.entry) ||
    hash(source) !== fixture.sha256) {
  throw new Error("The checked facts observer requires an exact pinned source");
}

let facts: unknown;
if (Bun.argv[2] === "native") {
  const observer = Bun.env.STARSTREAM_TARGET_CHECKED_FACTS_ORACLE ?? join(import.meta.dir, ".native-oracle");
  const receipt = await Bun.file(observer + ".provenance.json").json() as { nativePin: string; observerSha256: string };
  if (receipt.nativePin !== pins.starstream || receipt.observerSha256 !== hash(await Bun.file(observer).bytes())) {
    throw new Error("The checked facts observer does not match its frozen native receipt");
  }
  const response = Bun.spawnSync([observer], { stdin: source, stdout: "pipe", stderr: "pipe" });
  if (response.exitCode !== 0) throw new Error(response.stderr.toString());
  facts = JSON.parse(response.stdout.toString());
} else if (Bun.argv[2] === "krs") {
  const directory = await mkdtemp(join(tmpdir(), "starstream-target-checked-facts-"));
  try {
    const path = join(directory, fixture.entry);
    await Bun.write(path, source);
    const end = runDefinition("starstream-typecheck", "main", path);
    if (end.class !== "finished" || end.cells.typed_program === undefined) {
      throw new Error(`Checked program unavailable: ${end.reason ?? end.class}`);
    }
    facts = checkedSourceFacts(end.cells.typed_program);
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
} else {
  throw new Error("Expected native or krs checked source facts");
}
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
