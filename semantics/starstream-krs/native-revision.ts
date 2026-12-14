import { existsSync, readFileSync } from "node:fs";
import { join } from "node:path";

/** Names the checkout's working tree in place of a pinned Starstream commit. */
export const checkout = "checkout";

function git(repository: string, args: string[]) {
  const result = Bun.spawnSync(["git", ...args], { cwd: repository, stdout: "pipe", stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return result.stdout;
}

export function nativeSource(repository: string, revision: string, path: string) {
  if (revision === checkout) return readFileSync(join(repository, path));
  return git(repository, ["show", `${revision}:${path}`]);
}

export function nativeFiles(repository: string, revision: string, directory: string) {
  if (revision === checkout) {
    const listed = git(repository, ["ls-files", "-z", "--cached", "--others", "--exclude-standard", "--deduplicate", "--", directory]);
    return listed.toString().split("\0").filter((path) => path && existsSync(join(repository, path)));
  }
  const listed = git(repository, ["ls-tree", "-r", "--name-only", revision, "--", directory]);
  return listed.toString().trim().split("\n").filter(Boolean);
}
