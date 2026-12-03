import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

const nativeFixtures = join(packageDirectory, "../../starstream-to-wasm/tests/multifile");
export const workspaces = {
  "main.star": {
    root: join(nativeFixtures, "helper_script_exported"),
    files: ["main.star", "helpers/extra.star"],
    witness: "starstream-to-wasm/tests/multifile.rs::helper_script_is_exported",
    exports: { "helper-export": "helper_script", "helper-called-from-entry": "run" },
  },
  "sub/nested.star": {
    root: join(nativeFixtures, "importer_relative"),
    files: ["sub/nested.star", "helpers/math.star"],
    witness: "starstream-to-wasm/tests/multifile.rs::imports_are_importer_relative",
    exports: { "importer-relative": "run" },
  },
  "entry-with-test.star": {
    root: join(packageDirectory, "interpret/kink/fixtures/execution/test-declarations"),
    files: ["entry-with-test.star", "with-test.star"],
    witness: "Ordinary execution with embedded tests in the selected entry and an imported helper module",
    exports: { "embedded-tests-checked-graph": "run" },
  },
} as const;
