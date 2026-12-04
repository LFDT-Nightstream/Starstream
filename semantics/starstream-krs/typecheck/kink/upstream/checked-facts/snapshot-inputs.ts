import assert from "node:assert/strict";
import { join } from "node:path";

const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";

export function pinnedSnapshotFile(repository: string, file: string): Buffer {
  const result = Bun.spawnSync(["git", "-C", repository, "show", `${revision}:${file}`]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}

export async function checkedSnapshotCatalog(entry: string, model: string, repository: string) {
  if (entry === "blockheight.star") {
    const file = "starstream-to-wasm/wit/cardano.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, file)).bytes()), pinnedSnapshotFile(repository, file));
    return Bun.file(join(model, "../cardano-ledger-krs/starstream-wit-bindings.json")).json();
  }
  if (entry === "import_public_key.star") {
    const file = "starstream-to-wasm/wit/ledger.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, file)).bytes()), pinnedSnapshotFile(repository, file));
    const { ledgerRuntimeBindings }: typeof import("../../../../../starstream-ledger-krs/wit-bindings") =
      await import(join(model, "../starstream-ledger-krs/wit-bindings.ts"));
    return { $map: Object.entries(ledgerRuntimeBindings()).map(([name, signature]) => [
      name, "Type" in signature ? {
        $ctor: { "starstream_typed_ast::host::Signature::Type": [
          signature.Type.interface, signature.Type.name, signature.Type.ty,
        ] },
      } : signature,
    ]) };
  }
  return undefined;
}
