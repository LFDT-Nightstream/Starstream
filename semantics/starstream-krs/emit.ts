// Run from the repository root so Cargo reads the tracked pins during metadata
// discovery. KRS builds its collectors under a configured workspace's target/
// so the collector and the definition use the same local KRS facade.
import { readdirSync } from "node:fs";
import { dirname, join, relative, resolve } from "node:path";

const semantics = resolve(import.meta.dir, "..");
const root = dirname(semantics);

export function findFlows(dir = semantics): string[] {
  const paths: string[] = [];
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    if (["target", "node_modules", ".kink-flow", ".git"].includes(entry.name)) continue;
    const path = join(dir, entry.name);
    if (entry.isDirectory()) paths.push(...findFlows(path));
    else if (entry.name === "FLOW.toml") paths.push(path);
  }
  return paths.sort();
}

if (import.meta.main) {
  const corpora = findFlows().map(dirname);
  const selected = Bun.argv.slice(2).map(arg => resolve(arg));
  for (const dir of selected) {
    if (!corpora.includes(dir)) throw new Error("Unknown corpus directory: " + dir);
  }
  for (const dir of selected.length ? selected : corpora) {
    const project = relative(semantics, dir).split("/")[0];
    const workspace = project === "cardano-ledger-krs" ? "starstream-krs" : project;
    const ownWorkspace = ["starstream-ledger-krs", "starstream-interleaving-krs"].includes(workspace);
    const target = join(ownWorkspace ? join(semantics, workspace) : import.meta.dir, "target");
    const corpus = relative(root, dir);
    console.log("Emitting", corpus);
    const result = Bun.spawnSync([
      Bun.env.KRS ?? "krs", "kink", "emit",
      "--manifest-path", join(semantics, workspace, "Cargo.toml"), "--corpus", corpus,
    ], { cwd: root, env: { ...Bun.env, CARGO_TARGET_DIR: target }, stderr: "inherit" });
    if (result.exitCode !== 0) {
      console.error(result.stdout.toString());
      process.exit(result.exitCode || 1);
    }
  }
}
