import { expect, test } from "vitest";
import { digest, encodeDigest, parseDigest } from "../src/index.ts";

test("digest of a view on a `SharedArrayBuffer`", async () => {
  const want = await digest(new Uint8Array(8));
  const shared = new SharedArrayBuffer(8);
  expect(await digest(new Uint8Array(shared))).toEqual(want);
  expect(await digest(Buffer.from(shared))).toEqual(want);
});

test("parse digest", async () => {
  const raw = await digest(new Uint8Array(8));
  const text = encodeDigest(raw);
  expect(parseDigest(text)).toEqual(raw);
  expect(() => parseDigest("B" + text.slice(1).toUpperCase())).toThrow();
  expect(() => parseDigest("bqqq" + text.slice(4))).toThrow();
  expect(() => parseDigest(text.slice(0, -1) + "b")).toThrow();
});
