import assert from "node:assert/strict";

type Frontend = Pick<typeof import("@midnightntwrk/k-rust-wasm"), "initSync" | "parseProgram">;
const bindings = Bun.env.KRUST_TYPED_MODULE;
const wasm = Bun.env.KRUST_TYPED_WASM;
if (!bindings || !wasm) throw Error("Set KRUST_TYPED_MODULE and KRUST_TYPED_WASM");
const frontend: Frontend = await import(bindings);
frontend.initSync(await Bun.file(wasm).arrayBuffer());

const baseline = await Bun.file(new URL("./lexical-boundary.k", import.meta.url)).text();
const grammars = {
  baseline,
  splitComparison: baseline.replace('Atom ">=" Atom', 'Atom ">" "=" Atom'),
  fusedUnit: baseline.replace('| "(" ")" [symbol(unitType)]', '| "()" [symbol(unitType)]'),
};
const cases = [
  { source: "let G<A>=v", expected: [false, true, false] },
  { source: "let G<A> =v", expected: [true, true, true] },
  { source: "let G<G<A>>=v", expected: [false, true, false] },
  { source: "let G<G<A>> =v", expected: [true, true, true] },
  { source: "cmp v>=v", expected: [true, true, true] },
  { source: "cmp v> =v", expected: [false, true, false] },
  { source: "let ()=v", expected: [true, true, true] },
  { source: "let ( )=v", expected: [true, true, false] },
  { source: "method()", expected: [true, true, false] },
  { source: "method( )", expected: [true, true, true] },
];
const rows = cases.map(({ source, expected }) => {
  const results = Object.entries(grammars).map(([grammar, definition]) => {
    try {
      const parsed = frontend.parseProgram({
        definition, moduleName: "LEXICAL-BOUNDARY", sort: "Pgm", program: source,
        programSourceName: "boundary.probe", includePrelude: true,
      });
      assert.equal(parsed.kast.term.node, "KApply");
      return { grammar, accepted: true, label: parsed.kast.term.label.name, kast: parsed.kast };
    } catch (error) {
      return { grammar, accepted: false, message: String(error) };
    }
  });
  assert.deepEqual(results.map((result) => result.accepted), expected, source);
  return { source, results };
});
const accepted = (source: string, grammar: string) => {
  const result = rows.find((row) => row.source === source)?.results.find((obs) => obs.grammar === grammar);
  assert.ok(result?.accepted && "kast" in result);
  return result.kast;
};
assert.deepEqual(accepted("let ( )=v", "baseline"), accepted("let ()=v", "baseline"));
assert.deepEqual(accepted("cmp v> =v", "splitComparison"), accepted("cmp v>=v", "baseline"));
assert.deepEqual(accepted("let G<G<A>>=v", "splitComparison"), accepted("let G<G<A>> =v", "baseline"));
console.log(JSON.stringify(rows, null, 2));
