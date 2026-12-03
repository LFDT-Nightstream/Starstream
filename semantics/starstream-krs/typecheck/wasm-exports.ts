// Decode binary WIT with the standard Wasm tooling and retain Starstream's callable types.

const integerTypes = {
  u8: "U8", u16: "U16", u32: "U32", u64: "U64",
  s8: "I8", s16: "I16", s32: "I32", s64: "I64",
} as const;

type Members = "End" | { More: { head: ValueType; rest: Members } };
type ValueType = typeof integerTypes[keyof typeof integerTypes] | "Bool" | "Unit" | { Tuple: { members: Members } };
type WitType = string | number;
type WitFunction = { kind: string; params: { type: WitType }[]; result?: WitType | null };
type WitDocument = {
  worlds: { name: string; imports: Record<string, { function?: WitFunction }> }[];
  types: { kind: { tuple?: { types: WitType[] } } | string }[];
};

export type WasmExport = { Export: { name: string; source_name: string; parameters: ValueType[]; result: ValueType } };

function valueType(ref: WitType, types: WitDocument["types"]): ValueType | undefined {
  if (typeof ref === "string") {
    if (ref === "bool") return "Bool";
    return Object.hasOwn(integerTypes, ref) ? integerTypes[ref as keyof typeof integerTypes] : undefined;
  }
  const kind = types[ref]?.kind;
  if (typeof kind !== "object" || !kind.tuple) return undefined;
  const elements = kind.tuple.types.map((element) => valueType(element, types));
  if (!elements.every((element) => element !== undefined)) return undefined;
  const members = elements.reduceRight<Members>((rest, head) => ({ More: { head, rest } }), "End");
  return { Tuple: { members } };
}

export function wasmExports(bytes: Uint8Array): WasmExport[] {
  const importedWorld = "starstream-krs-imported-library";
  const result = Bun.spawnSync([
    Bun.env.WASM_TOOLS ?? "wasm-tools", "component", "wit", "--json", "--importize",
    "--importize-out-world-name", importedWorld,
  ], { stdin: bytes, stdout: "pipe", stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  const { types, worlds } = JSON.parse(result.stdout.toString()) as WitDocument;
  const [world, ...other] = worlds.filter(({ name }) => name === importedWorld);
  if (!world || other.length) throw new Error("Expected exactly one imported Wasm world");

  const exports: WasmExport[] = [];
  for (const [name, item] of Object.entries(world.imports)) {
    const signature = item.function;
    if (signature?.kind !== "freestanding") continue;
    const parameters = signature.params.map(({ type }) => valueType(type, types));
    const resultType = signature.result == null ? "Unit" : valueType(signature.result, types);
    if (resultType !== undefined && parameters.every((parameter) => parameter !== undefined)) {
      exports.push({ Export: { name, source_name: name.replaceAll("-", "_"), parameters, result: resultType } });
    }
  }
  return exports;
}
