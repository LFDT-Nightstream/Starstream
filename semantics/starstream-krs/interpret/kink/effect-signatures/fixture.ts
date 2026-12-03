import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";

const diagnostics = join(packageDirectory, "typecheck/diagnostics-kink/cases");

export const fixtures = {
  "imported-effect-handler.star": { source: join(diagnostics, "codegen/imported-effect-handler.star"), stage: "codegen" },
  "option-effect-return.star": { source: join(diagnostics, "component/option-effect-return.star"), stage: "component" },
  "handled-option-result.star": { source: join(import.meta.dir, "handled-option-result.star"), stage: "guest" },
} as const;

export type Entry = keyof typeof fixtures;
