import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";

export const entry = "if_abi.star";
export const consumer = join(packageDirectory, "../../starstream-to-wasm/tests/inputs", entry);
export const providerDirectory = join(packageDirectory, "integration/kink/fixtures/host");
export const cases = [
  { scenario: "present", provider: "abi-argument-present.star" },
  { scenario: "absent", provider: "abi-argument-absent.star" },
] as const;
