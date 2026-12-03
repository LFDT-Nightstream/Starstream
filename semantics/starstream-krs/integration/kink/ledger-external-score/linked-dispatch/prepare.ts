import { deepStrictEqual, strictEqual } from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { pinnedRevision, repository, sourceFile } from "../../score-runtime/fixture";

const native = Bun.env.STARSTREAM_LEDGER_EXTERNAL_SCORE_ORACLE ??
  join(import.meta.dir,"../../handoffs/native-ledger-oracle/target/debug/starstream-pinned-ledger-external-score-oracle");

export async function pinnedSource() {
  const pin = await pinnedRevision();
  strictEqual(pin,"87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a");
  const original = Bun.spawnSync(["git","show",pin + ":" + sourceFile],{cwd:repository});
  strictEqual(original.exitCode,0,original.stderr.toString());
  deepStrictEqual(Buffer.from(await Bun.file(join(repository,sourceFile)).arrayBuffer()), Buffer.from(original.stdout));
  return Buffer.from(original.stdout);
}

export function captureNative(source: Uint8Array, artifacts: string) {
  const result = Bun.spawnSync([native,artifacts,"--linked-observation"],{stdin:source,stdout:"pipe",stderr:"pipe"});
  strictEqual(result.exitCode,0,result.stderr.toString());
  return result.stdout;
}

if (import.meta.main) {
  const source = await pinnedSource();
  const generated = join(import.meta.dir,"generated");
  const artifacts = join(generated,"artifacts");
  await mkdir(artifacts,{recursive:true});
  const observation = captureNative(source,artifacts);
  await Bun.write(join(generated,"score.star"),source);
  await Bun.write(join(generated,"linked.native.json"),observation);
}
