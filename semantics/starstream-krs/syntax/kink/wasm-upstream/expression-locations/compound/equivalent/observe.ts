import assert from "node:assert/strict";
import { observeEnvelopes, type Observation } from "../observe";

const adjacentDelimiters = new Set([")", ",", ";"].map(token => token.charCodeAt(0)));
const layoutBytes = new Set([9, 10, 11, 12, 13, 32]);
const closingParenthesis = ")".charCodeAt(0);
const fieldSeparator = ".".charCodeAt(0);

function selectedEnvelopes(bytes: Buffer, observations: Observation[]) {
  return observations.filter(({ kind, range: [, end] }) => {
    if (kind === "binary") {
      return adjacentDelimiters.has(bytes[end]) && !layoutBytes.has(bytes[end - 1]);
    }
    return kind === "call" && bytes[end - 1] === closingParenthesis && bytes[end] === fieldSeparator;
  }).map(({ owner, kind, operator, range }) => ({ owner, kind, operator, range }))
    .sort((left, right) => left.range[0] - right.range[0] || left.range[1] - right.range[1]);
}

type Request = {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };
};

const { protocol, inputs }: Request = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
const bytes = Buffer.from(inputs.source.$hex, "hex");
const pins = Bun.TOML.parse(await Bun.file(import.meta.dir + "/../../qualified/SOURCES.toml").text()) as {
  case: { id: string; sha256: string; needs_sha256lib?: boolean }[];
};
const pin = pins.case.find(({ id }) => id === inputs.entry_path);
assert.ok(pin, "Expected a source from the native Wasm snapshot corpus");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), pin.sha256);
assert.equal(Boolean(inputs.needs_sha256lib), Boolean(pin.needs_sha256lib));

const observations = await observeEnvelopes(bytes, Boolean(inputs.needs_sha256lib), mode);
const selected = selectedEnvelopes(bytes, observations);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(selected) }, readings: [] }));
