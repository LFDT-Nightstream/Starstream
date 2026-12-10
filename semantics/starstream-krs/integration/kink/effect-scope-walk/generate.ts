import { mkdir } from "node:fs/promises";
import { resolve } from "node:path";
import { checkout, nativeSource } from "../../../native-revision";

const nativeTest = "starstream-proving-runtime/tests/effect_stack_walk.rs";
const repository = resolve(import.meta.dir, "../../../../..");
const test = nativeSource(repository, checkout, nativeTest).toString();
const original = test.match(/const OUTER_HANDLER: &str = r#"([\s\S]*?)"#;/)?.[1];
const addition = test.match(/\) \+ r#"([\s\S]*?)"#;/)?.[1];
const compact = test.match(/\) \+ "(utxo NestedRaiser [^"]+)";/)?.[1];
const from = "raise Nested();\n        }";
const to = "let nested = NestedRaiser::new();\n        }";
if (original === undefined || addition === undefined || compact === undefined ||
    original.split(from).length !== 2 ||
    test.split(String.raw`"raise Nested();\n        }",`).length !== 3 ||
    test.split(String.raw`"let nested = NestedRaiser::new();\n        }",`).length !== 3) {
  throw new Error("The multipart effect-scope inputs have an unexpected source shape");
}
const constructed = original.replace(from, to);
const directory = resolve(import.meta.dir, "cases");
await mkdir(directory, { recursive: true });
await Promise.all([
  Bun.write(resolve(directory, "raise-from-handler.star"), original),
  Bun.write(resolve(directory, "raise-from-constructor.star"), constructed + addition),
  Bun.write(resolve(directory, "quint-constructor.star"), constructed + compact),
]);
