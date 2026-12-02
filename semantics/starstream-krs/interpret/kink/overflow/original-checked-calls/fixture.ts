import { basename, join, resolve } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { readToml } from "../../../../kink-evidence";
import { exactInteger, nativeTest, revision, type Width } from "../matrix-source";

type Expected = { kind: "trap" } | { kind: "return"; value?: bigint };
type Call = { export: string; arguments: bigint[]; expected: Expected };
type Plan = { selector: string; entry: string; directory: string; id: string; legacyExport: string;
  source: string; width: Width; call: Call; };
type MappedSuite = { path: string; tests: { name: string; evidence: string[] }[] };
type LegacyFlow = { program: { id: string; inputs?: {
  check_overflows?: boolean;
  actions?: { CallScript: { name: string; arguments: unknown[] } }[];
} }[] };
const minimum64 = -(1n << 63n);
const maximum64 = (1n << 63n) - 1n;
const matrixTests = new Set([
  "test_overflow_traps_for_every_width",
  "test_unchecked_arithmetic_wraps_for_every_width",
  "test_signed_division_is_floored_for_every_width",
  "test_unsigned_division_truncates",
]);

function integer(expression: string) {
  const formula = expression.trim().match(/^(-?\d+|i64::(?:MIN|MAX))(?:\s*\/\s*(\d+))?(?:\s*([+-])\s*(\d+))?$/);
  if (!formula) throw new Error(`Unrecognized pinned integer expression ${expression}`);
  const [, base, divisor = "1", sign = "+", offset = "0"] = formula;
  const value = base === "i64::MIN" ? minimum64 : base === "i64::MAX" ? maximum64 : BigInt(base);
  return value / BigInt(divisor) + (sign === "+" ? 1n : -1n) * BigInt(offset);
}

const argumentsOf = (operands: string) => operands.trim() ? operands.split(",").map(integer) : [];

function rawSource(test: string) {
  const source = test.match(/let source = r"([\s\S]*?)";/)?.[1];
  if (source === undefined) throw new Error("Pinned case lacks its raw Starstream source");
  return source;
}

function scalarCalls(test: string): Call[] {
  const calls = [...test.matchAll(/let result = execute_wasm\(&wasm, "([^"]+)", &\[([^\]]*)\]\);/g)];
  return calls.map((match, index) => {
    const [, exportName, operands] = match;
    const start = match.index! + match[0].length;
    const next = calls[index + 1]?.index ?? test.indexOf("\n}", start);
    if (next <= start) throw new Error(`Missing pinned assertion on ${exportName}(${operands})`);
    const assertion = test.slice(start, next);
    const trap = /assert!\(\s*result\.is_err\(\)/.test(assertion);
    const successful = /assert!\(\s*result\.is_ok\(\)/.test(assertion);
    const value = assertion.match(/assert_eq!\(result\.unwrap\(\)\[0\], ([^)]+)\);/)?.[1];
    if (trap === successful || (trap && value !== undefined)) {
      throw new Error(`Unrecognized pinned result assertion on ${exportName}(${operands})`);
    }
    return { export: exportName, arguments: argumentsOf(operands), expected: trap
      ? { kind: "trap" } : { kind: "return", value: value === undefined ? undefined : integer(value) } };
  });
}

function discardedCalls(test: string): Call[] {
  const cases = test.match(/let cases: [^=]*= \[([\s\S]*?)\];/)?.[1];
  const calls = [...(cases ?? "").matchAll(/\("([^"]+)", &\[([^\]]*)\]\),/g)]
    .map<Call>(([, exportName, operands]) => ({
      export: exportName, arguments: argumentsOf(operands), expected: { kind: "trap" },
    }));
  const ordinary = test.match(/assert_eq!\(execute_wasm\(&wasm, "([^"]+)", &\[([^\]]*)\]\), Ok\(vec!\[([^\]]+)\]\)\);/);
  if (calls.length !== 7 || !ordinary || !test.includes("not_trapping.is_empty()")) {
    throw new Error("Unrecognized pinned discarded-expression assertions");
  }
  const [, exportName, operands, value] = ordinary;
  return [...calls, { export: exportName, arguments: argumentsOf(operands),
    expected: { kind: "return", value: integer(value) } }];
}

function literalMinimum(test: string, entry: string) {
  const width = entry.match(/^integer-min-(i8|i16|i32|i64)\.star$/)?.[1] as Width | undefined;
  const template = test.match(/&format!\(("script fn min\(\)[^"\n]+")\)/)?.[1];
  if (!width || !template || !test.includes('assert_int_call(&wasm, ty, "min", &[], Some(min))')) {
    throw new Error(`Unrecognized pinned literal-minimum assertion for ${entry}`);
  }
  const minimum = -(1n << (BigInt(width.slice(1)) - 1n));
  const source = (JSON.parse(template) as string).replaceAll("{ty}", width).replaceAll("{min}", String(minimum))
    .replaceAll("{{", "{").replaceAll("}}", "}");
  return { source, width, call: { export: "min", arguments: [],
    expected: { kind: "return", value: minimum } } satisfies Call };
}

export async function pinnedCases(): Promise<Plan[]> {
  const repository = resolve(packageDirectory, "../..");
  const original = Bun.spawnSync(["git", "show", `${revision}:${nativeTest}`], { cwd: repository });
  if (original.exitCode !== 0) throw new Error(original.stderr.toString());
  const contents = original.stdout.toString();
  const starts = [...contents.matchAll(/^fn (test_[a-z0-9_]+)\(\) \{/gm)];
  const tests = new Map(starts.map((entry, index) => [entry[1], contents.slice(entry.index, starts[index + 1]?.index)]));
  const [assertions, compatibility] = await Promise.all([
    readToml<{ suite: MappedSuite[] }>(join(packageDirectory, "docs/upstream-assertions.toml")),
    readToml<LegacyFlow>(join(packageDirectory, "integration/kink/FLOW.toml")),
  ]);
  const suite = assertions.suite.find((item) => item.path === nativeTest);
  if (!suite) throw new Error("Missing pinned overflow assertion inventory");
  const legacy = new Map(compatibility.program.map(({ id, inputs }) => [id, inputs]));
  const plans: Plan[] = [];
  for (const { name: selector, evidence } of suite.tests) {
    if (matrixTests.has(selector)) continue;
    const rust = tests.get(selector);
    if (!rust) throw new Error(`No pinned Rust body for ${selector}`);
    const literal = selector === "test_negative_literal_minimum_for_every_width";
    const discarded = selector === "test_discarded_arithmetic_still_traps";
    const available = literal ? [] : discarded ? discardedCalls(rust) : scalarCalls(rust);
    if (!literal && available.length !== evidence.length) throw new Error(`Wrong original call count for ${selector}`);
    for (const variant of evidence) {
      const [path, suffix = "call"] = variant.split("#");
      const entry = basename(path);
      const directory = basename(entry, ".star");
      if (!/^[a-z0-9-]+\.star$/.test(entry) || !/^[a-z0-9,-]+$/.test(suffix)) {
        throw new Error(`Invalid mapped fixture identity ${variant}`);
      }
      const inputs = legacy.get(variant);
      const [record, ...extra] = inputs?.actions ?? [];
      if (inputs?.check_overflows !== true || !record?.CallScript || extra.length) {
        throw new Error(`Missing original checked policy or single compatibility call for ${variant}`);
      }
      const { name: legacyExport, arguments: originalArgs } = record.CallScript;
      const args = originalArgs.map(exactInteger);
      const candidate = literal ? literalMinimum(rust, entry) : {
        width: "i64" as const, source: rawSource(rust),
        call: available.find(({ export: name, arguments: values }) =>
          (name.replaceAll("-", "_") === legacyExport || (name === "test" && legacyExport === "check_add")) &&
          args.length === values.length && args.every((value, index) => value === values[index])),
      };
      const call = candidate.call;
      if (!call || call.arguments.length !== args.length ||
          args.some((value, index) => value !== call.arguments[index]) ||
          (literal && legacyExport !== call.export)) throw new Error(`No corresponding original call for ${variant}`);
      plans.push({ selector, entry, directory, id: suffix, legacyExport, call, source: candidate.source, width: candidate.width });
    }
  }
  if (plans.length !== 97 || new Set(plans.map(({ directory, id }) => `${directory}/${id}`)).size !== plans.length) {
    throw new Error("The remaining pinned overflow calls do not match the 97 exact fixture IDs");
  }
  return plans;
}
