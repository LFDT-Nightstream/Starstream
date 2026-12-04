import { readFileSync } from "node:fs";
import { parseExactJson } from "../../krs-run";
import type { Ast, ParseModuleSource } from "../module-graph";

export type DeclarationOrigin = {
  kind: "Helper" | "Coordinator" | "Abi";
  name: string;
  start: number;
  end: number;
  declaration: [number, number];
  parameters: [number, number][] | null;
  parameterNames: [number, number][] | null;
  methods?: { name: string; start: number; end: number }[];
};

export type PathImportOrigin = { definition: number; span: [number, number] };

export function locatedSourceParser(
  executable: string, definitionIr: string, onOrigins?: (module: string, declarations: DeclarationOrigin[], pathImports?: PathImportOrigin[]) => void,
): ParseModuleSource {
  return (file, module) => {
    const result = Bun.spawnSync([executable, definitionIr, module], { stdin: readFileSync(file) });
    if (result.exitCode !== 0) throw new Error(result.stderr.toString());
    const { ast, declarations, pathImports } = parseExactJson(result.stdout.toString()) as {
      ast: unknown; declarations: DeclarationOrigin[]; pathImports?: PathImportOrigin[];
    };
    if (typeof ast !== "string" && (typeof ast !== "object" || ast === null || Array.isArray(ast))) {
      throw new Error(`Unexpected typed AST for ${module}`);
    }
    onOrigins?.(module, declarations, pathImports);
    return ast as Ast;
  };
}
