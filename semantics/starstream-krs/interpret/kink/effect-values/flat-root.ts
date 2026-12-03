import { opaqueRoot } from "./opaque-root";
export type ScalarType = "Bool" | "U8" | "U16" | "U64" | "I32" | "I64";
type Scalar = { lane: "i32" | "i64"; bits: string };

function integer(value: unknown): bigint {
  if (typeof value === "number" && Number.isSafeInteger(value)) return BigInt(value);
  const tagged = typeof value === "object" && value !== null && "$int" in value ? value.$int : undefined;
  const decimal = tagged ?? (JSON.isRawJSON(value) ? JSON.stringify(value) : undefined);
  if (typeof decimal !== "string" || !/^-?\d+$/.test(decimal)) {
    throw new Error(`Expected an exact runtime integer, found ${JSON.stringify(value)}`);
  }
  return BigInt(decimal);
}

export function flatten(ty: ScalarType, value: unknown): Scalar {
  if (ty === "Bool") {
    if (typeof value !== "boolean") throw new Error("Expected a runtime Boolean");
    return { lane: "i32", bits: value ? "1" : "0" };
  }
  if (!/^[UI](8|16|32|64)$/.test(ty)) throw new Error(`Unsupported logical effect scalar ${ty}`);
  const number = integer(value);
  const width = Number(ty.slice(1));
  const signed = ty.startsWith("I");
  const inRange = signed ? BigInt.asIntN(width, number) : BigInt.asUintN(width, number);
  if (number !== inRange) throw new Error(`Runtime value ${number} is outside ${ty}`);
  const laneWidth = width === 64 ? 64 : 32;
  return { lane: `i${laneWidth}`, bits: BigInt.asUintN(laneWidth, number).toString() };
}

export function flatRoot(values: readonly Scalar[]) {
  const words: bigint[] = [];
  let wide = 0n;
  for (const [index, { lane, bits }] of values.entries()) {
    const value = BigInt(bits);
    words.push(BigInt.asUintN(32, value));
    if (lane === "i64") {
      words.push(value >> 32n);
      wide |= 1n << BigInt(Math.min(index, 63));
    }
  }
  const schema = [BigInt(Buffer.from("SSFL").readUInt32LE()), BigInt(values.length),
    BigInt.asUintN(32, wide), wide >> 32n] as const;
  const committed = words.length <= 4 ? words : opaqueRoot(schema, words);

  const root = Buffer.alloc(32);
  committed.forEach((word, index) => root.writeBigUInt64LE(word, index * 8));
  return { $hex: root.toString("hex") };
}
