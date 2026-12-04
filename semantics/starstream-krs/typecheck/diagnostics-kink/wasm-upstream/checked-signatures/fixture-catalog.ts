import { join } from "node:path";
import { ledgerRuntimeBindings } from "../../../../../starstream-ledger-krs/wit-bindings";

export async function fixtureCatalog(entry: string) {
  if (entry === "blockheight.star") {
    return Bun.file(join(import.meta.dir, "../../../../../cardano-ledger-krs/starstream-wit-bindings.json")).json();
  }
  if (entry === "import_public_key.star") {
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
