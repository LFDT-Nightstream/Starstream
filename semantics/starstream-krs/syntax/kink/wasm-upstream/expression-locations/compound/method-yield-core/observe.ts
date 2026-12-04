import assert from "node:assert/strict";
import { observeEnvelopes, type Observation } from "../observe";

type Range = [number, number];
type Mode = "native" | "krs";
type Read = { owner: string; range: Range };
type Control = {
  non_padded: string[];
  native_padded: Range;
  krs_padded: Range;
};
type Controls = {
  "method-heads": Control & { native_reads: Read[]; krs_reads: Read[] };
  "yield-wrappers": Control & { native_initializer: Range };
};
type Fixture = {
  id: string;
  sha256: string;
  method_heads: number;
  standalone_yields: number;
  needs_sha256lib?: boolean;
};
type Request = {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };
};

const { protocol, inputs } = await Bun.stdin.json() as Request;
assert.equal(protocol, "kink-implementation/6");
const [, , mode, selection] = Bun.argv;
assert.ok(mode === "native" || mode === "krs");
assert.ok(selection === "method-head" || selection === "standalone-yield" || selection === "padded-wrapper");
const manifest = Bun.TOML.parse(await Bun.file(import.meta.dir + "/FIXTURES.toml").text()) as { fixture: Fixture[] };
const fixture = manifest.fixture.find(({ id }) => id === inputs.entry_path);
assert.ok(fixture, "Expected an original wrapper fixture or authored control");
assert.equal(Boolean(inputs.needs_sha256lib), Boolean(fixture.needs_sha256lib));
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), fixture.sha256);
const observations = await observeEnvelopes(bytes, Boolean(fixture.needs_sha256lib), mode);

function ordered(selected: Observation[]) {
  return selected.map(({ owner, kind, range }) => ({ owner, kind, range }))
    .sort((left, right) => left.range[0] - right.range[0] || left.range[1] - right.range[1]);
}

let observed: Observation[];
if (fixture.id.startsWith("inputs/")) {
  assert.notEqual(selection, "padded-wrapper");
  const kind = selection === "method-head" ? "method-head" : "yield";
  observed = observations.filter(row => row.kind === kind);
  assert.equal(observed.length, kind === "method-head" ? fixture.method_heads : fixture.standalone_yields);
  assert.ok(observed.length > 0, fixture.id);
} else {
  const controls = Bun.TOML.parse(await Bun.file(import.meta.dir + "/CONTROLS.toml").text()) as Controls;
  const methods = fixture.id === "method-heads.star";
  assert.ok(methods || fixture.id === "yield-wrappers.star");
  const control = methods ? controls["method-heads"] : controls["yield-wrappers"];
  const kind = methods ? "method-head" : "yield";
  const rows = observations.filter(row => row.kind === kind);
  const padded = rows.filter(row => row.owner === "padded");
  assert.deepEqual(padded.map(row => row.range), [control[mode === "native" ? "native_padded" : "krs_padded"]]);
  if (methods) {
    const reads = observations.filter(row => row.kind === "field-access").map(({ owner, range }) => ({ owner, range }));
    assert.deepEqual(reads, controls["method-heads"][mode === "native" ? "native_reads" : "krs_reads"]);
  } else {
    const initializer = rows.filter(row => row.owner === "expression").map(row => row.range);
    assert.deepEqual(initializer, mode === "native" ? [controls["yield-wrappers"].native_initializer] : []);
  }
  const core = rows.filter(row => typeof row.owner === "string" && control.non_padded.includes(row.owner));
  assert.deepEqual(core.map(row => row.owner), control.non_padded);
  assert.equal(rows.length, core.length + padded.length + Number(!methods && mode === "native"));
  observed = selection === "padded-wrapper" ? padded : core;
}

console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(ordered(observed)) }, readings: [] }));
