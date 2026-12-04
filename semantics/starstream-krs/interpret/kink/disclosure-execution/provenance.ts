import { join, resolve } from "node:path";

export const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
export const repository = resolve(import.meta.dir, "../../../../..");
export const nativeSource = join(import.meta.dir, "observe-native.rs");
export const nativeWorkspaceSource = join(import.meta.dir, "observe-workspace.rs");
export const oraclePath = (root: string) => join(root, "observe-disclosure");

async function sha256(path: string) {
  return new Bun.CryptoHasher("sha256").update(await Bun.file(path).arrayBuffer()).digest("hex");
}

export async function provenance(directory: string, mode: "source" | "workspace" = "source") {
  return {
    native_revision: pin,
    source_sha256: await sha256(mode === "workspace" ? nativeWorkspaceSource : nativeSource),
    binary_sha256: await sha256(oraclePath(directory)),
  };
}
