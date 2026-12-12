import { join } from "node:path";

const oracle =
  Bun.env.STARSTREAM_NATIVE_ORACLE ??
  join(import.meta.dir, "../../target/debug/starstream-native-oracle");

const raw = await Bun.stdin.text();
const run = Bun.spawnSync([oracle, "--component-wit"], {
  stdin: Buffer.from(raw),
  stdout: "pipe",
  stderr: "pipe",
});

if (run.exitCode !== 0) {
  console.error(run.stderr.toString());
  process.exit(run.exitCode ?? 1);
}

const answer = JSON.parse(run.stdout.toString()) as {
  end: string;
  message?: string;
  refused?: { reason?: string };
};

if (answer.end === "final") {
  console.log(JSON.stringify({ end: "final", cells: { outcome: "completed" }, readings: [] }));
} else if (answer.end === "rejected") {
  console.log(JSON.stringify({ end: "final", cells: { outcome: "rejected" }, readings: [] }));
} else {
  console.log(JSON.stringify(answer));
}
