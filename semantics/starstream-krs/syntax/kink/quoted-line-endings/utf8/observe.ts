import assert from "node:assert/strict";
import { join } from "node:path";
import { parseSource } from "../../../run";

type QuotedDeclaration =
  | { NamedTest: { description: string } }
  | { ImportDependency: { path: string } };

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
assert.equal(request.protocol, "kink-implementation/6");
const { entry_path: entry, source } = request.inputs;
assert.ok(entry === "import-path.star" || entry === "test-description.star" || entry === "unicode-whitespace-inside-quoted-token.star");
const path = join(import.meta.dir, "fixtures", entry);
const bytes = await Bun.file(path).bytes();
assert.deepEqual(Buffer.from(bytes), Buffer.from(source.$hex, "hex"));

async function nativeAst() {
  const oracle = Bun.env.STARSTREAM_TARGET_PARSER_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_TARGET_PARSER_ORACLE to the pinned AST observer");
  const { nativePin, observerSha256 } = await Bun.file(oracle + ".provenance.json").json();
  assert.equal(nativePin, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");
  assert.equal(observerSha256, Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"));
  const ast = new TextDecoder("utf-8", { fatal: true }).decode(bytes);
  const response = Bun.spawnSync([oracle, "--parse"], {
    stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs: { ast: { $text: ast } } })),
    stdout: "pipe",
    stderr: "pipe",
  });
  assert.equal(response.exitCode, 0, response.stderr.toString());
  const observation = JSON.parse(response.stdout.toString());
  assert.equal(observation.end, "final");
  return observation.cells.ast as QuotedDeclaration;
}

const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
const ast = mode === "native" ? await nativeAst() : parseSource(path) as QuotedDeclaration;
let value: string;
if (entry === "import-path.star") {
  assert.ok("ImportDependency" in ast);
  value = ast.ImportDependency.path;
} else {
  assert.ok("NamedTest" in ast);
  value = ast.NamedTest.description;
}
assert.equal(typeof value, "string");
const decodedUtf8 = Buffer.from(value, "utf8").toString("hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: decodedUtf8 }, readings: [] }));
