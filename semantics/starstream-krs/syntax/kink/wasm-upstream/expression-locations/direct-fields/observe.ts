import assert from "node:assert/strict";
import { withWorkspaceFixture } from "../../../workspace-fixture";
import { nativeSnapshotSource } from "../../native-source-fixture";
import { observeTypedFields, type Field } from "./typed-fields";

type Request = {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };
};
type SourceInventory = { case: { id: string; sha256: string; needs_sha256lib?: boolean }[] };

export async function nativeFields(bytes: Buffer, needsSha256lib: boolean): Promise<Field[]> {
  const oracle = Bun.env.STARSTREAM_NATIVE_DIRECT_FIELDS;
  assert.ok(oracle, "Set STARSTREAM_NATIVE_DIRECT_FIELDS to the frozen native observer");
  const fixture = await nativeSnapshotSource({ $hex: bytes.toString("hex") }, needsSha256lib,
    "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
  return withWorkspaceFixture(fixture, (_root, entry) => {
    const result = Bun.spawnSync([oracle, "--direct-expression-fields", entry]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    const response = JSON.parse(result.stdout.toString()) as { declarations: { leaves: Field[] }[] };
    return response.declarations.flatMap(({ leaves }) => leaves);
  });
}

export function sourceOrder(fields: Field[]) {
  return fields.map(({ kind, spelling, range }) => ({ kind, spelling, range }))
    .sort((left, right) => left.range[0] - right.range[0] || left.range[1] - right.range[1]);
}

if (import.meta.main) {
  const { protocol, inputs }: Request = await Bun.stdin.json();
  assert.equal(protocol, "kink-implementation/6");
  const mode = Bun.argv[2];
  assert.ok(mode === "native" || mode === "krs");
  const bytes = Buffer.from(inputs.source.$hex, "hex");
  const pins = Bun.TOML.parse(await Bun.file(import.meta.dir + "/../qualified/SOURCES.toml").text()) as SourceInventory;
  const pin = pins.case.find(({ id }) => id === inputs.entry_path);
  assert.ok(pin, "Expected a source from the native Wasm snapshot corpus");
  assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), pin.sha256);
  assert.equal(Boolean(inputs.needs_sha256lib), Boolean(pin.needs_sha256lib));
  const observations = mode === "native"
    ? await nativeFields(bytes, Boolean(inputs.needs_sha256lib))
    : await observeTypedFields(bytes, inputs.entry_path);
  const projected = sourceOrder(observations);
  const decoder = new TextDecoder("utf-8", { fatal: true });
  for (const { range: [start, end], spelling } of projected) {
    assert.ok(Number.isSafeInteger(start) && Number.isSafeInteger(end) && 0 <= start && start < end && end <= bytes.length);
    assert.equal(decoder.decode(bytes.subarray(start, end)), spelling);
  }
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(projected) }, readings: [] }));
}
