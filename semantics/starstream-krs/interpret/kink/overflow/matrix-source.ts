import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";

export const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const nativeTest = "starstream-to-wasm/tests/overflow.rs";
export const selector = "test_overflow_traps_for_every_width";
export const matrixWidths = ["i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64"] as const;
export type Width = typeof matrixWidths[number];
export const matrixEntry = (width: Width) => `integer-matrix-${width}.star`;
export const matrixFile = (width: Width) => join(packageDirectory, "interpret/kink/fixtures/arithmetic", matrixEntry(width));

export function pinnedMatrixSource(width: Width) {
  const repository = resolve(packageDirectory, "../..");
  const upstream = Bun.spawnSync(["git", "show", `${revision}:${nativeTest}`], { cwd: repository });
  if (upstream.exitCode !== 0) throw new Error(upstream.stderr.toString());
  const compile = upstream.stdout.toString().match(/fn compile_arithmetic\([\s\S]*?\n}\n/)?.[0];
  const binary = compile?.match(/("script fn \{name\}[^"\n]+")/)?.[1];
  const unary = compile?.match(/("script fn neg\(x: \{ty\}\)[^"\n]+")/)?.[1];
  const operations = [...(compile ?? "").matchAll(/\("([a-z]+)", "([+*/%-])"\),/g)];
  if (!binary || !unary || operations.map(([, name]) => name).join(",") !== "add,sub,mul,div,rem") {
    throw new Error("Unexpected pinned integer-matrix source recipe");
  }
  const render = (template: string) => (JSON.parse(template) as string)
    .replaceAll("{ty}", width).replaceAll("{{", "{").replaceAll("}}", "}");
  let source = operations.map(([, name, operator]) =>
    render(binary).replaceAll("{name}", name).replaceAll("{op}", operator)).join("");
  if (width.startsWith("i")) source += render(unary);
  if (!readFileSync(matrixFile(width)).equals(Buffer.from(source))) {
    throw new Error(`Current ${width} fixture differs from the pinned upstream source recipe`);
  }
  return source;
}

export function exactInteger(value: unknown): bigint {
  if (typeof value === "bigint") return value;
  if (typeof value === "number" && Number.isSafeInteger(value)) return BigInt(value);
  const decimal = typeof value === "object" && value !== null && "$int" in value
    ? value.$int : JSON.isRawJSON(value) ? JSON.stringify(value) : undefined;
  if (typeof decimal !== "string" || !/^-?\d+$/.test(decimal)) throw new Error("Expected an exact integer");
  return BigInt(decimal);
}

export function integerInput(value: bigint) {
  return value >= BigInt(Number.MIN_SAFE_INTEGER) && value <= BigInt(Number.MAX_SAFE_INTEGER)
    ? value.toString() : `{ "$int" = "${value}" }`;
}
