import { matrixEntry, matrixWidths, type Width } from "../matrix-source";

export const selector = "test_unchecked_arithmetic_wraps_for_every_width";
export const widths = matrixWidths;
export type Variant = { id: string; name: string; arguments: readonly bigint[]; result: bigint };

export function widthForEntry(entry: string) {
  return widths.find((width) => matrixEntry(width) === entry);
}

export function variants(width: Width): Variant[] {
  const bits = BigInt(width.slice(1));
  const signed = width.startsWith("i");
  const minimum = signed ? -(1n << (bits - 1n)) : 0n;
  const maximum = (1n << (signed ? bits - 1n : bits)) - 1n;
  const calls: Variant[] = [
    { id: "wrapping-add-maximum", name: "add", arguments: [maximum, 1n], result: minimum },
    { id: "wrapping-sub-minimum", name: "sub", arguments: [minimum, 1n], result: maximum },
  ];
  if (signed) {
    calls.push({ id: "wrapping-neg-minimum", name: "neg", arguments: [minimum], result: minimum });
    if (width === "i8" || width === "i16") {
      calls.push({ id: "wrapping-div-minimum", name: "div", arguments: [minimum, -1n], result: minimum });
    }
    calls.push(
      { id: "wrapping-div-floor", name: "div", arguments: [-3n, 16n], result: -1n },
      { id: "wrapping-rem-floor", name: "rem", arguments: [-3n, 16n], result: 13n },
    );
  }
  return calls;
}
