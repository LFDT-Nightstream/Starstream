import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../../typecheck/run";
import { checkedScripts } from "../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { classifyCheckedScripts, type ScriptSignature } from "./classification";
import { nativeOracle, pin } from "./fixture";

const controls = join(import.meta.dir, "controls");
const history = await Bun.file(join(import.meta.dir, "evidence", "identity-gap.json")).json();
assert.equal(history.native_revision, pin);

async function sourceFixture(id: string, expectedHash: string) {
  const entry = join(controls, id + ".star");
  const source = await Bun.file(entry).bytes();
  const source_sha256 = new Bun.CryptoHasher("sha256").update(source).digest("hex");
  assert.equal(source_sha256, expectedHash, id);
  return { entry, source, source_sha256 };
}

function checked(entry: string) {
  const end = checkGraph(loadModuleGraph(entry, controls));
  assert.equal(end.class, "finished", end.reason);
  return end as Parameters<typeof checkedScripts>[0];
}

function native(source: Uint8Array, mode: string) {
  const output = Bun.spawnSync([nativeOracle, mode], { stdin: source });
  assert.equal(output.exitCode, 0, output.stderr.toString());
  return JSON.parse(output.stdout.toString());
}

const identities = [];
for (const [id, representation] of [["option", "Option"], ["result", "Result"]] as const) {
  const recorded = history.identities[id];
  const { entry, source, source_sha256 } = await sourceFixture(id + "_identity", recorded.source_sha256);
  const end = checked(entry);
  const [script, ...extra] = checkedScripts(end);
  assert.ok(script && extra.length === 0);
  const checked_parameter_types = script.parameters.map(parameter => {
    assert.ok("Value" in parameter || "Parameter" in parameter);
    const term = ("Value" in parameter ? parameter.Value : parameter.Parameter).ty;
    assert.ok(typeof term === "object" && "Enum" in term);
    return term.Enum;
  });
  assert.deepEqual(checked_parameter_types.map(type => type.representation), [representation, "Variant"], id);
  assert.deepEqual(checked_parameter_types[0].variants, checked_parameter_types[1].variants, id);

  const native_scripts = native(source, "compare-types") as ScriptSignature[];
  assert.deepEqual(classifyCheckedScripts(end), native_scripts, id);
  const native_parameter_types = native_scripts[0].parameters.map(([, { type }]) => type);
  assert.deepEqual(native_parameter_types, recorded.native_parameter_types, id);
  identities.push({ id, source_sha256, checked_parameter_types, native_parameter_types });
}

const parameterRepresentations = {
  builtin_option_to_variant: "Option", variant_to_builtin_option: "Variant",
  builtin_option_to_builtin_option: "Option", variant_to_variant: "Variant",
} as const;
const returns = [];
for (const [id, representation] of Object.entries(parameterRepresentations)) {
  const recorded = history.returns.find((row: { id: string }) => row.id === id);
  assert.ok(recorded, id);
  const { entry, source, source_sha256 } = await sourceFixture(id, recorded.source_sha256);
  const native_typecheck = native(source, "--typecheck");
  assert.deepEqual(native_typecheck, recorded.native_typecheck, id);

  const end = checked(entry);
  const [script, ...extra] = checkedScripts(end);
  assert.ok(script?.name === "convert" && extra.length === 0, id);
  assert.equal(script.parameters.length, 1, id);
  const [parameter] = script.parameters;
  assert.ok("Value" in parameter || "Parameter" in parameter, id);
  const argument = ("Value" in parameter ? parameter.Value : parameter.Parameter).ty;
  const result = script.result;
  assert.ok(typeof argument === "object" && "Enum" in argument, id);
  assert.ok(typeof result === "object" && "Enum" in result, id);
  assert.equal(argument.Enum.representation, representation, id);
  assert.equal(result.Enum.representation, recorded.native_component.result_representation, id);
  assert.deepEqual(argument.Enum.variants, result.Enum.variants, id);

  const emitted = Bun.spawnSync([nativeOracle, "convert"], { stdin: source });
  const error = emitted.stderr.toString();
  assert.equal(emitted.exitCode, 101, error);
  assert.ok(error.includes(recorded.native_component.location + ":"), error);
  assert.ok(error.includes(recorded.native_component.cause), error);
  returns.push({ id, source_sha256, native_typecheck, krs_typecheck: end.class,
    checked_parameter_representation: argument.Enum.representation,
    checked_result_representation: result.Enum.representation,
    native_component: recorded.native_component,
  });
}

console.log(JSON.stringify({ native_revision: pin, identities, returns }, null, 2));
