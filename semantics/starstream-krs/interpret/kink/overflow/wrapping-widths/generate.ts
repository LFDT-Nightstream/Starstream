import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { checkedMatrix } from "../matrix-artifact";
import { integerInput, matrixEntry, nativeTest, revision } from "../matrix-source";
import { selector, variants, widths } from "./fixture";

const generated = join(import.meta.dir, "generated");

for (const width of widths) {
  const cases = join(generated, "cases", width);
  await mkdir(cases, { recursive: true });
  await Bun.write(join(generated, `${width}.checked.json`), JSON.stringify(await checkedMatrix(width)));
  for (const { id, name, arguments: args, result } of variants(width)) {
    await Bun.write(join(cases, `${id}.toml`), `[provenance]
found_by = "${nativeTest}::${selector}"
reason = "Pinned ${revision.slice(0, 12)} wrapping ${width} assertion ${name}(${args.join(", ")})"

[inputs]
PGM = { "$data-file" = "../../${width}.checked.json" }
ENTRY = "${matrixEntry(width)}"
CHECK_OVERFLOWS = false
ACTIONS = [{ CallExport = { name = "${name}", arguments = [${args.map(integerInput).join(", ")}] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "guest_outcome"]

[expect.cells]
outcome = "completed"
guest_outcome = { Returned = { ty = "${width.toUpperCase()}", value = ${integerInput(result)}, resources = {} } }
`);
  }
}
