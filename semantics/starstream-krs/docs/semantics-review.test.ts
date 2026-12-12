import { expect, test } from "bun:test";
import { join } from "node:path";

const root = join(import.meta.dir, "../..");
const load = (file: string) => Bun.file(join(import.meta.dir, file)).text();

type Task = {
  id: string;
  level: number;
  after: string[];
  findings: string[];
  completion: string;
  status: string;
  evidence: string[];
  control: string;
  limit: string;
};

test("the original plan retains every obligation and dependency in order", async () => {
  const { task } = Bun.TOML.parse(await load("semantics-review.toml")) as { task: Task[] };
  // Digest of the original plan columns only. Review judgments can change.
  const plan = task.map(({ id, level, after, findings, completion }) => [id, level, after, findings, completion]);
  expect(new Bun.CryptoHasher("sha256").update(JSON.stringify(plan)).digest("hex"))
    .toBe("81523043e855e306ddb8f77694ed681a63e3781de0293a45a2507a9ebe2dd7bb");
  const seen = new Set<string>();
  for (const row of task) {
    for (const dependency of row.after) expect(seen.has(dependency), row.id).toBe(true);
    seen.add(row.id);
    expect(["covered", "partial", "deferred", "open"]).toContain(row.status);
    expect(row.control.trim().length).toBeGreaterThan(0);
    expect(row.limit.trim().length).toBeGreaterThan(0);
    expect(row.evidence.length).toBeGreaterThan(0);
    for (const path of row.evidence) expect(await Bun.file(join(root, path)).exists(), path).toBe(true);
  }
  expect(seen.size).toBe(47);
  expect(new Set(task.flatMap(row => row.findings)).size).toBe(76);
});

test("the two historical queues retain their original keys including overlaps", async () => {
  const [, ...rows] = (await load("semantics-review-cases.tsv")).trimEnd().split("\n");
  const keys = rows.map(row => {
    const fields = row.split("\t");
    expect(fields.length).toBe(9);
    expect(["gap", "claim", "peer", "expect"]).toContain(fields[7]);
    return fields.slice(0, 3);
  });
  expect(keys.filter(key => key[2] === "-")).toHaveLength(91);
  expect(keys.filter(key => key[2] !== "-")).toHaveLength(57);
  expect(new Bun.CryptoHasher("sha256").update(JSON.stringify(keys)).digest("hex"))
    .toBe("ff6df7a87541539156b83ac76bf08d36f40def072c9f85124de0350c6c9ee538");
});
