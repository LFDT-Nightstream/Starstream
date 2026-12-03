import { matrixEntry, matrixWidths, type Width } from "../matrix-source";

export const signedSelector = "test_signed_division_is_floored_for_every_width";
export const unsignedSelector = "test_unsigned_division_truncates";
export type Variant = {
  id: string;
  name: "div" | "rem";
  arguments: readonly [bigint, bigint];
  result: bigint;
};

export const selector = (width: Width) => width.startsWith("i") ? signedSelector : unsignedSelector;
export const widthForEntry = (entry: string) => matrixWidths.find((width) => matrixEntry(width) === entry);

export function variants(width: Width): Variant[] {
  const bits = BigInt(width.slice(1));
  if (width.startsWith("u")) {
    const max = (1n << bits) - 1n;
    return [
      { id: "truncating-div-maximum", name: "div", arguments: [max, 16n], result: max / 16n },
      { id: "truncating-rem-maximum", name: "rem", arguments: [max, 16n], result: max % 16n },
    ];
  }
  const min = -(1n << (bits - 1n));
  const pairs = [
    ["positive-positive", 3n, 16n, 0n, 3n],
    ["negative-positive", -3n, 16n, -1n, 13n],
    ["positive-negative", 3n, -16n, -1n, -13n],
    ["negative-negative", -3n, -16n, 0n, -3n],
    ["exact", -6n, 3n, -2n, 0n],
    ["near-minimum", min + 1n, 2n, min / 2n, 1n],
  ] as const;
  const calls = pairs.flatMap<Variant>(([id, x, y, quotient, remainder]) => [
    { id: `floor-div-${id}`, name: "div", arguments: [x, y], result: quotient },
    { id: `floor-rem-${id}`, name: "rem", arguments: [x, y], result: remainder },
  ]);
  calls.push({ id: "floor-rem-minimum", name: "rem", arguments: [min, -1n], result: 0n });
  return calls;
}
