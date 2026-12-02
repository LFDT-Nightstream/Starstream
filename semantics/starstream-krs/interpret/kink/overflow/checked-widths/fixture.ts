import { matrixEntry, type Width } from "../matrix-source";

export const widths = ["i8", "i16", "i32", "i64", "u8", "u16", "u32"] as const;
export type CheckedWidth = typeof widths[number];
export type Variant = {
  id: string;
  name: string;
  arguments: readonly bigint[];
  result: bigint | "trap";
};

export function widthForEntry(entry: string) {
  return widths.find((width) => matrixEntry(width) === entry);
}

export function variants(width: Width): Variant[] {
  const bits = BigInt(width.slice(1));
  const signed = width.startsWith("i");
  const minimum = signed ? -(1n << (bits - 1n)) : 0n;
  const maximum = (1n << (signed ? bits - 1n : bits)) - 1n;
  const half = 1n << (bits / 2n);
  const common: Variant[] = [
    { id: "checked-add-maximum-overflow", name: "add", arguments: [maximum, 1n], result: "trap" },
    { id: "checked-add-maximum", name: "add", arguments: [maximum - 1n, 1n], result: maximum },
    { id: "checked-mul-maximum-overflow", name: "mul", arguments: [maximum, 2n], result: "trap" },
    { id: "checked-mul-maximum", name: "mul", arguments: [maximum, 1n], result: maximum },
    { id: "checked-div-maximum", name: "div", arguments: [maximum, 1n], result: maximum },
  ];
  if (!signed) return [...common,
    { id: "checked-sub-underflow", name: "sub", arguments: [0n, 1n], result: "trap" },
    { id: "checked-sub-zero", name: "sub", arguments: [maximum, maximum], result: 0n },
    { id: "checked-mul-square-overflow", name: "mul", arguments: [half, half], result: "trap" },
    { id: "checked-mul-maximum-product", name: "mul", arguments: [half - 1n, half + 1n], result: maximum },
  ];
  return [...common,
    { id: "checked-add-minimum-overflow", name: "add", arguments: [minimum, -1n], result: "trap" },
    { id: "checked-add-minimum", name: "add", arguments: [minimum + 1n, -1n], result: minimum },
    { id: "checked-sub-minimum-overflow", name: "sub", arguments: [minimum, 1n], result: "trap" },
    { id: "checked-sub-maximum-overflow", name: "sub", arguments: [maximum, -1n], result: "trap" },
    { id: "checked-sub-minimum", name: "sub", arguments: [minimum + 1n, 1n], result: minimum },
    { id: "checked-mul-minimum-overflow", name: "mul", arguments: [minimum, -1n], result: "trap" },
    { id: "checked-mul-negative-maximum", name: "mul", arguments: [-1n, maximum], result: minimum + 1n },
    { id: "checked-div-minimum-overflow", name: "div", arguments: [minimum, -1n], result: "trap" },
    { id: "checked-div-minimum", name: "div", arguments: [minimum, 1n], result: minimum },
    { id: "checked-neg-minimum-overflow", name: "neg", arguments: [minimum], result: "trap" },
    { id: "checked-neg-maximum", name: "neg", arguments: [maximum], result: -maximum },
  ];
}
