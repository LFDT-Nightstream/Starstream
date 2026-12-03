import { join } from "node:path";
import { packageDirectory } from "../../krs-run";

const oracle = Bun.env.STARSTREAM_NATIVE_AST_ORACLE ?? Bun.env.STARSTREAM_WHILE_NATIVE_AST
  ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const response = Bun.spawnSync([oracle, Bun.argv[2]], { stdin: Buffer.from(await Bun.stdin.text()) });
if (response.exitCode !== 0) throw Error(response.stderr.toString());
await Bun.write(Bun.stdout, response.stdout);
