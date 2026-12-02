import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { packageDirectory } from "../../../../../krs-run";
import { parseSource } from "../../../../../syntax/run";
import { checkAst } from "../../../../run";

const enumOrder = "match_arms_enum_variant_order_mismatch_error";
const reasons = new Map([
  ["if_branch_mismatch_with_integer_literal_error", "branch-type-mismatch"],
  ["if_else_record_field_order_mismatch_error", "branch-type-mismatch"],
  [enumOrder, "match-arm-type-mismatch"],
  ["match_arms_record_field_order_mismatch_error", "match-arm-type-mismatch"],
  ["match_arms_record_shape_mismatch_error", "match-arm-type-mismatch"],
]);
const { protocol, inputs } = JSON.parse(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { source: { $hex: string } };
};
strictEqual(protocol, "kink-implementation/6");
const source = Buffer.from(inputs.source.$hex, "hex").toString("utf8");
const upstream = Bun.TOML.parse(await Bun.file(new URL("../../FLOW.toml", import.meta.url)).text()) as {
  program: { id: string; text?: string }[];
};
const matches = upstream.program.filter(({ id, text }) =>
  text === source && id.startsWith("typecheck::tests::") && reasons.has(id.slice("typecheck::tests::".length)));
strictEqual(matches.length, 1, "Expected one exact upstream source");
const test = matches[0].id.slice("typecheck::tests::".length);
const expectedReason = reasons.get(test);
ok(expectedReason);

function nativeCode() {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--graph-check"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: { source: inputs.source, entry_path: test + ".star" } })),
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString()) as { end: string; refused?: { reason: string } };
  strictEqual(answer.end, "rejected");
  const code = /^type:entry:(E[0-9]{4})$/.exec(answer.refused?.reason ?? "")?.[1];
  ok(code, "Expected one native typechecking diagnostic");
  return code;
}

type KastNode = { label?: { name: string }; args?: KastNode[]; token?: string };

async function checkUniqueFinalState(ast: unknown, directory: string, expected: string) {
  const path = join(directory, "case.json");
  await Bun.write(path, JSON.stringify({ inputs: { PGM: ast } }));
  const result = Bun.spawnSync([
    Bun.env.KRS ?? "krs", "search", "--package", "starstream-typecheck", "--definition", "main",
    "--case", path, "--mode", "final", "--output", "json",
  ], { cwd: packageDirectory });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const { search } = JSON.parse(result.stdout.toString()) as {
    search: { complete: boolean; solutions: { state: { term: KastNode } }[] };
  };
  strictEqual(search.complete, true);
  strictEqual(search.solutions.length, 1, "Expected a unique final checker state");
  const cells = search.solutions[0].state.term.args;
  const cell = (name: string) => cells?.find((candidate) => candidate.label?.name === name)?.args?.[0];
  strictEqual(cell("<outcome>")?.token, '"rejected"');
  strictEqual(cell("<reason>")?.token, JSON.stringify(expected));
  strictEqual(cell("<typedProgram>")?.args?.[0]?.label?.name, ".List");
}

async function krsCode(expected: string) {
  const directory = await mkdtemp(join(tmpdir(), "starstream-control-join-"));
  try {
    const path = join(directory, test + ".star");
    await Bun.write(path, source);
    const ast = parseSource(path);
    let answer: ReturnType<typeof checkAst> | undefined;
    try {
      answer = checkAst(ast);
    } catch (error) {
      const message = String(error);
      if (test !== enumOrder || !message.includes("error[krs::exec::result]") ||
          !/the backend returned \d+ defined states/.test(message)) throw error;
      await checkUniqueFinalState(ast, directory, expected);
    }
    if (answer !== undefined) {
      strictEqual(answer.class, "refused");
      strictEqual(answer.cells.outcome, "rejected");
      strictEqual(answer.reason, expected);
      deepStrictEqual(answer.cells.typed_program, { Definitions: { definitions: [] } });
    }
    return "E0008";
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

const diagnostic = Bun.argv[2] === "--native" ? nativeCode() : await krsCode(expectedReason);
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
