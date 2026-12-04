import assert from "node:assert/strict";
import { join } from "node:path";

type Source = { $text: string };
type Request = { protocol: string; inputs: { ast: Source } };
type Case = { id: string; source_sha256: string };
const request = await Bun.stdin.json() as Request;
assert.equal(request.protocol,"kink-implementation/6");
assert.equal(typeof request.inputs.ast.$text,"string");
const provenance = Bun.TOML.parse(await Bun.file(join(import.meta.dir,"PROVENANCE.toml")).text()) as {
  case: (Case & { control: string })[];
  control: Case[];
};
const sha256 = (source: string) => Bun.CryptoHasher.hash("sha256",source,"hex");
const input = provenance.case.find(row => row.source_sha256 === sha256(request.inputs.ast.$text));
assert.ok(input,"Unknown original comment fixture");
const control = provenance.control.find(row => row.id === input.control);
assert.ok(control,`Missing erased control for ${input.id}`);

const flow = Bun.TOML.parse(await Bun.file(join(import.meta.dir,"FLOW.toml")).text()) as {
  program: { id: string; text: string }[];
};
const program = flow.program.find(row => row.id === control.id);
assert.ok(program,`Missing erased fixture ${control.id}`);
assert.equal(sha256(program.text),control.source_sha256);

const observer = join(import.meta.dir,"../../observe-native-ast.ts");
const result = Bun.spawnSync(["bun",observer,"--parse"],{
  stdin: Buffer.from(JSON.stringify({
    ...request,
    inputs: { ...request.inputs, ast: { $text: program.text } },
  })),
});
assert.equal(result.exitCode,0,result.stderr.toString());
await Bun.write(Bun.stdout,result.stdout);
