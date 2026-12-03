import { join } from "node:path";

const path = Bun.env.STARSTREAM_NATIVE_INTERPRETER ??
  join(import.meta.dir, "native-oracle/target/release/starstream-native-interpreter-oracle");
if (!await Bun.file(path).exists()) {
  console.log(JSON.stringify({
    end: "unavailable",
    reason: `Build the native interpreter oracle or set STARSTREAM_NATIVE_INTERPRETER. Expected ${path}.`,
    readings: [],
  }));
} else {
  const child = Bun.spawn([path], { stdin: "inherit", stdout: "inherit", stderr: "inherit" });
  process.exitCode = await child.exited;
}
