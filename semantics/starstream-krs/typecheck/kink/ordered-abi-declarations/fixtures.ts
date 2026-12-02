export const positives = {
  "chained-deferred-call.star": ["chained-deferred-call.star"],
  "imported-chained-result.star": ["transitive/imported-chained-result.star", "transitive/provider.star"],
  "deferred-erased-utxo-argument.star": ["deferred-erased-utxo-argument.star"],
  "abi-erased-impl.star": ["abi-erased-impl.star"],
  "admitted-record-field.star": ["admitted-record-field.star"],
  "entry.star": ["imports/entry.star", "imports/defs.star"],
} as const;

export const negatives = {
  "abi-result-forward.star": { native: "E0011", reason: "unknown-parameter-type" },
  "abi-result-self.star": { native: "E0011", reason: "unknown-parameter-type" },
  "abi-result-missing.star": { native: "E0011", reason: "unknown-parameter-type" },
  "chained-unknown-member.star": { native: "E0048", reason: "abi-method-not-found" },
  "erased-reject-scalar.star": { native: "E0031", reason: "call-argument-type" },
  "abi-impl-param-mismatch.star": { native: "E0031", reason: "call-argument-type" },
  "record-wrong-abi-value.star": { native: "E0008", reason: "record-field-type" },
  "record-before-abi.star": { native: "E0011", reason: "unknown-parameter-type" },
  "record-bad-type.star": { native: "E0011", reason: "unknown-parameter-type" },
  "duplicate-abi.star": { native: "E0012", reason: "type-already-defined" },
} as const;

export function fixtureSources(entry: string): readonly string[] {
  if (Object.hasOwn(positives, entry)) return positives[entry as keyof typeof positives];
  if (Object.hasOwn(negatives, entry)) return [entry];
  throw Error(`Unknown ordered declaration fixture ${entry}`);
}

export const fixtureEntries = [...Object.keys(positives), ...Object.keys(negatives)];
