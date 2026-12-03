const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  `${import.meta.dir}/../handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle`;
const captured = Bun.spawnSync([oracle, "--effect-scope-walk"], {
  stdin: Buffer.from(await Bun.stdin.arrayBuffer()), stdout: "pipe", stderr: "pipe",
});
if (captured.exitCode !== 0) throw new Error(captured.stderr.toString());
await Bun.write(Bun.stdout, captured.stdout);
