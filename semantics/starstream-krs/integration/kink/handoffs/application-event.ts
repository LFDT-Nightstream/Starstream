// The original transaction handoff carries one disclosed Starstream i64.
export function decodeEventAmount(hex: string): bigint {
  const bytes = Buffer.from(hex, "hex");
  let value = 0n;
  let shift = 0n;
  for (const [index, byte] of bytes.entries()) {
    value |= BigInt(byte & 0x7f) << shift;
    shift += 7n;
    if ((byte & 0x80) !== 0) continue;
    if (index !== bytes.length - 1 || index >= 10) break;
    if ((byte & 0x40) !== 0) value -= 1n << shift;
    if (BigInt.asIntN(64, value) === value) return value;
    break;
  }
  throw new Error("Invalid i64 application-event payload");
}

export function encodeEventAmount(amount: number): string {
  let value = BigInt(amount);
  const bytes: number[] = [];
  for (;;) {
    const limb = Number(value & 0x7fn);
    value >>= 7n;
    if ((value === 0n && (limb & 0x40) === 0) || (value === -1n && (limb & 0x40) !== 0)) {
      bytes.push(limb);
      return Buffer.from(bytes).toString("hex");
    }
    bytes.push(limb | 0x80);
  }
}

export function encodeUnsignedEventAmount(amount: number | bigint): string {
  if (typeof amount === "number" && !Number.isSafeInteger(amount)) {
    throw new Error("Expected an exactly represented unsigned event argument");
  }
  let value = BigInt(amount);
  if (BigInt.asUintN(64, value) !== value) throw new Error("Expected a u64 application-event argument");
  const bytes: number[] = [];
  do {
    const limb = Number(value & 0x7fn);
    value >>= 7n;
    bytes.push(value === 0n ? limb : limb | 0x80);
  } while (value !== 0n);
  return Buffer.from(bytes).toString("hex");
}
