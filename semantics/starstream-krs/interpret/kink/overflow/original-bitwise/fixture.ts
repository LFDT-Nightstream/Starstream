import { resolve } from "node:path";
import { packageDirectory } from "../../../../krs-run";

const directory = resolve(packageDirectory, "syntax/kink/bitwise-upstream");
const provenance = Bun.TOML.parse(await Bun.file(resolve(directory, "SOURCES.toml")).text()) as {
  starstream: string;
  source: string;
  suite: string;
  case: { id: string; selector: string; file: string; sha256: string }[];
};
export const revision = provenance.starstream;
export const nativeTest = provenance.source;
type IntegerType = `${"i" | "u"}${8 | 16 | 32 | 64}`;
type ResultType = IntegerType | "bool";
type CoreCarrier = "i32" | "i64" | "i64_to_bool";
type Observation = {
  id: string;
  input: string;
  nativeLine: number;
  export: string;
  carrier: CoreCarrier;
  overflow: "checked" | "wrapping";
  argumentExpressions: string[];
  expected: string;
};
type Delta = {
  selectors: { suite: string; name: string; observations: Partial<Observation>[] }[];
};

export function nativeInteger(expression: string): bigint {
  switch (expression) {
    case "i32::MIN": return -(1n << 31n);
    case "i64::MIN":
    case "(1u64 << 63) as i64": return -(1n << 63n);
    case "1u64 << 63": return 1n << 63n;
  }
  const literal = /^(-?)(\d+|0b[01]+|0x[0-9a-f]+)(?:u64)?$/.exec(expression);
  if (!literal) throw new Error(`Unmapped pinned Rust integer literal: ${expression}`);
  const [, sign, magnitude] = literal;
  return sign === "-" ? -BigInt(magnitude) : BigInt(magnitude);
}

function languageArgument(argument: bigint, ty: IntegerType) {
  const bits = Number(ty.slice(1));
  return ty.startsWith("u") ? BigInt.asUintN(bits, argument) : BigInt.asIntN(bits, argument);
}

export function languageType(ty: ResultType) {
  return ty === "bool" ? "Bool" : ty.toUpperCase();
}

function runtimeResult(expression: string) {
  if (expression === "integer-trap") return { kind: "trap" } as const;
  const value = expression === "true" ? true : expression === "false" ? false : nativeInteger(expression);
  return { kind: "return", value } as const;
}

export async function pinnedCalls() {
  const data = Bun.TOML.parse(await Bun.file(resolve(packageDirectory, "docs/main-reference-delta.toml")).text()) as Delta;
  const entries = new Map(provenance.case.map((input) => [input.id, input]));
  const seen = new Set<string>();
  const calls = await Promise.all(data.selectors.filter(({ suite }) => suite === provenance.suite)
    .flatMap(({ name: selector, observations }) => observations
      .filter((row): row is Observation => row.carrier !== undefined)
      .map(async (row) => {
        if (seen.has(row.id) || !row.id.startsWith(`${selector}/`)) throw new Error(`Invalid assertion ID: ${row.id}`);
        seen.add(row.id);
        const input = entries.get(row.input);
        if (!input || input.selector !== selector) throw new Error(`Missing original source for ${row.id}`);
        const path = resolve(directory, input.file);
        const bytes = await Bun.file(path).arrayBuffer();
        if (Bun.CryptoHasher.hash("sha256", bytes, "hex") !== input.sha256) throw new Error(`Source hash changed: ${path}`);
        const source = new TextDecoder().decode(bytes);
        const name = row.export.replaceAll("-", "_");
        // This reads the primitive signature of these pinned fixtures for their Core ABI conversion.
        const signature = [...source.matchAll(/^script fn (\w+)\(([^)]*)\) -> (\w+) \{/gm)]
          .find(([, exportName]) => exportName === name);
        if (!signature) throw new Error(`Missing export ${row.export} in ${row.input}`);
        const resultType = signature[3] as ResultType;
        const parameters = signature[2].split(", ").map((param) => param.split(": ")[1] as IntegerType);
        const nativeArguments = row.argumentExpressions.map(nativeInteger);
        if (parameters.length !== nativeArguments.length || parameters.some((ty) =>
          !/^[iu](8|16|32|64)$/.test(ty) || (ty.endsWith("64") ? !row.carrier.startsWith("i64") : row.carrier !== "i32")) ||
          (resultType === "bool") !== (row.carrier === "i64_to_bool")) {
          throw new Error(`Pinned source signature differs from the recorded Core carrier for ${row.id}`);
        }
        const argumentsForKrs = nativeArguments.map((argument, index) => languageArgument(argument, parameters[index]));
        return {
          ...row, selector, path, source, entry: `${row.input}.star`, name,
          resultType, nativeArguments, argumentsForKrs, checked: row.overflow === "checked",
          result: runtimeResult(row.expected),
        };
      })));
  if (calls.length !== 50) throw new Error(`Expected 50 pinned Core calls, found ${calls.length}`);
  return calls;
}
