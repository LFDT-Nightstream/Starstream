import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import type { DetachedTokenInput } from "../observe-krs";

export async function readFixture(): Promise<DetachedTokenInput> {
  const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: {
    source: DetachedTokenInput["payment_source"];
    entry_path: string;
    fixture_paths: string[];
    fixture_sources: DetachedTokenInput["token_source"][];
    fixture_arguments: number[];
  } };
  strictEqual(protocol, "kink-implementation/6");
  strictEqual(inputs.entry_path, "pay_to_public_key.star");
  deepStrictEqual(inputs.fixture_paths, ["token_attach.star"]);
  strictEqual(inputs.fixture_sources.length, 1);
  strictEqual(inputs.fixture_arguments.length, 2);
  const [initial_count, recipient] = inputs.fixture_arguments;
  ok(Number.isSafeInteger(initial_count) && Number.isSafeInteger(recipient));
  return { payment_source: inputs.source, token_source: inputs.fixture_sources[0], initial_count, recipient };
}

export function emitBoundary(cells: {
  entry_binding: { recipient: { argument: number; value: number }; token: { argument: number; index: number; process: number } };
  storage_boundary: { field: string; width: number; token: number; setter: number[]; terminal: number[] };
}) {
  const diagnostic = JSON.stringify(cells, (_key, value) =>
    value !== null && typeof value === "object" && !Array.isArray(value)
      ? Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]))
      : value,
  );
  console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
}
