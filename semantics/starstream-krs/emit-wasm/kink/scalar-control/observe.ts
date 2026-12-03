import { parseExactJson } from "../../../krs-run";
import { invokeComponent, withEmittedComponent } from "../wasmtime";

type ScalarType = "Unit" | "Bool" | "I8" | "I16" | "I32" | "I64" | "U8" | "U16" | "U32" | "U64";
type Program = { Definitions: { definitions: { Script?: { name: string; result: ScalarType } }[] } };
type Request = {
  protocol: string;
  inputs: {
    pgm: Program;
    check_overflows?: boolean;
    actions: { CallScript: { name: string; arguments: unknown[] } }[];
  };
};

function reading(type: ScalarType, output: string): string {
  if (type === "Unit" && output === "()") return "unit";
  if (type === "Bool" && (output === "true" || output === "false")) return `bool:${output}`;
  if (/^[IU](8|16|32|64)$/.test(type) && /^-?\d+$/.test(output)) {
    return `${type.toLowerCase()}:${output}`;
  }
  throw new Error(`Unexpected Wasmtime result for ${type}: ${output}`);
}

const request = parseExactJson(await Bun.stdin.text()) as Request;
if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
const { pgm, check_overflows = true, actions } = request.inputs;
const cells = await withEmittedComponent(pgm, check_overflows, undefined, (component) => {
  const observations: string[] = [];
  for (const { CallScript: { name, arguments: args } } of actions) {
    const definition = pgm.Definitions.definitions.find(({ Script }) => Script?.name === name)?.Script;
    if (!definition) throw new Error(`Missing checked export ${name}`);
    const result = invokeComponent(component, name, args);
    if (result.outcome === "trap") return { outcome: result.outcome, observations };
    observations.push(`script:${name}:${reading(definition.result, result.value)}`);
  }
  return { outcome: "completed", observations };
});
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
