import { matrixEntry, matrixFile, pinnedMatrixSource } from "../matrix-source";

export { exactInteger, integerInput, nativeTest, revision, selector } from "../matrix-source";
export const entry = matrixEntry("u64");
export const sourceFile = matrixFile("u64");

const maximum = (1n << 64n) - 1n;
const half = 1n << 32n;
type Variant = { id: string; name: string; arguments: readonly [bigint, bigint]; result: bigint | "trap" };
export const variants: Variant[] = [
  { id: "checked-add-maximum-overflow", name: "add", arguments: [maximum, 1n], result: "trap" },
  { id: "checked-add-maximum", name: "add", arguments: [maximum - 1n, 1n], result: maximum },
  { id: "checked-mul-maximum-overflow", name: "mul", arguments: [maximum, 2n], result: "trap" },
  { id: "checked-mul-maximum", name: "mul", arguments: [maximum, 1n], result: maximum },
  { id: "checked-div-maximum", name: "div", arguments: [maximum, 1n], result: maximum },
  { id: "checked-sub-underflow", name: "sub", arguments: [0n, 1n], result: "trap" },
  { id: "checked-sub-zero", name: "sub", arguments: [maximum, maximum], result: 0n },
  { id: "checked-mul-square-overflow", name: "mul", arguments: [half, half], result: "trap" },
  { id: "checked-mul-maximum-product", name: "mul", arguments: [half - 1n, half + 1n], result: maximum },
];

export const pinnedSource = () => pinnedMatrixSource("u64");
