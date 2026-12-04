import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { loadModuleGraph, loadWorkspaceGraph, type ParseModuleSource } from "../module-graph";

type Bytes = { $hex: string };
export type WorkspaceFixture = {
  entry_path: string;
  source: Bytes;
  fixture_paths: string[];
  fixture_sources: Bytes[];
  workspace: boolean;
};

async function writeSource(root: string, path: string, source: Bytes) {
  if (path.includes("\\") || path.split("/").some((part) => part === "" || part === "." || part === "..")) {
    throw new Error(`Invalid fixture path ${path}`);
  }
  const file = join(root, path);
  await mkdir(dirname(file), { recursive: true });
  await Bun.write(file, Buffer.from(source.$hex, "hex"));
}

export async function withWorkspaceFixture<T>(
  inputs: WorkspaceFixture, observe: (root: string, entry: string) => T | Promise<T>,
): Promise<T> {
  if (inputs.fixture_paths.length !== inputs.fixture_sources.length) {
    throw new Error("Fixture paths and sources have different lengths");
  }
  const root = await mkdtemp(join(tmpdir(), "starstream-source-graph-"));
  try {
    await writeSource(root, inputs.entry_path, inputs.source);
    const paths = new Set([inputs.entry_path]);
    for (const [index, path] of inputs.fixture_paths.entries()) {
      if (paths.has(path)) throw new Error(`Repeated fixture path ${path}`);
      paths.add(path);
      await writeSource(root, path, inputs.fixture_sources[index]);
    }
    return await observe(root, join(root, inputs.entry_path));
  } finally {
    await rm(root, { recursive: true, force: true });
  }
}

export function loadFixtureGraph(inputs: WorkspaceFixture, parse?: ParseModuleSource) {
  return withWorkspaceFixture(inputs, (root, entry) => inputs.workspace
    ? loadWorkspaceGraph(root, parse)
    : loadModuleGraph(entry, root, parse));
}
