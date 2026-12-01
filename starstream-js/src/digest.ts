/** Compute the ledger digest of `data`: its SHA-256. */
export async function digest(data: Uint8Array): Promise<Uint8Array> {
  const buf =
    data.buffer instanceof ArrayBuffer
      ? (data as Uint8Array<ArrayBuffer>)
      : new Uint8Array(data);
  return new Uint8Array(await crypto.subtle.digest("sha-256", buf));
}

/** Encode a ledger digest in its text form: the multibase base32-lower sha2-256 multihash. */
export function encodeDigest(digest: Uint8Array): string {
  if (digest.length !== 32) {
    throw new Error(`invalid digest: expected 32 bytes, got ${digest.length}`);
  }
  return "b" + base32Lower(Uint8Array.of(0x12, 0x20, ...digest));
}

const ALPHABET = "abcdefghijklmnopqrstuvwxyz234567";

function base32Lower(data: Uint8Array): string {
  let s = "";
  let bits = 0;
  let acc = 0;
  for (const byte of data) {
    acc = (acc << 8) | byte;
    bits += 8;
    while (bits >= 5) {
      bits -= 5;
      s += ALPHABET[(acc >> bits) & 31];
    }
  }
  if (bits > 0) {
    s += ALPHABET[(acc << (5 - bits)) & 31];
  }
  return s;
}

/** Parse a ledger digest from its text form: the multibase base32-lower sha2-256 multihash. */
export function parseDigest(text: string): Uint8Array {
  if (!/^b[a-z2-7]{55}$/.test(text)) {
    throw new Error("invalid digest: expected base32-lower sha2-256 multihash");
  }
  const bytes: number[] = [];
  let bits = 0;
  let acc = 0;
  for (const c of text.slice(1)) {
    acc = ((acc << 5) | ALPHABET.indexOf(c)) & 0xffff;
    bits += 5;
    if (bits >= 8) {
      bits -= 8;
      bytes.push((acc >> bits) & 0xff);
    }
  }
  if (acc & ((1 << bits) - 1)) {
    throw new Error("invalid digest: non-canonical encoding");
  }
  if (bytes[0] !== 0x12 || bytes[1] !== 0x20) {
    throw new Error("invalid digest: not a sha2-256 multihash");
  }
  return Uint8Array.from(bytes.slice(2));
}
