import assert from "node:assert/strict";
import { nativeDiagnosticCategory, observeNativeCheck } from "../../../../native-diagnostic";
import { fixture } from "./fixtures";

type StringTerm = string | { $string: string };
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { graph: { Modules: { entries: StringTerm[] } } };
};
assert.equal(protocol, "kink-implementation/6");
const { entries } = inputs.graph.Modules;
assert.equal(entries.length, 1);
const [name] = entries;
const entry = typeof name === "string" ? name : name.$string;
assert.ok(entry.endsWith(".star"));
const source = await Bun.file(fixture(entry.slice(0, -".star".length))).text();
const native = observeNativeCheck(source, entry);
const reason = nativeDiagnosticCategory(native, {
  E0048: "abi-method-not-found",
  E0001: "unbound-name",
});
assert.ok("message" in native && typeof native.message === "string", "Expected a rendered native diagnostic");
console.log(JSON.stringify({
  end: "rejected", refused: { end: "crate::module_graph::reject", reason }, readings: [], message: native.message,
}));
