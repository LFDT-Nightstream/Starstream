import { resolve } from "node:path";

export const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const test = "starstream-proving-runtime/tests/effect_values.rs";
const wide = "outer_handler_receives_arguments_and_returns_a_wide_scalar";
const narrow = "handler_results_preserve_scalar_widths_and_signed_bits";

export function readFixtures() {
  const repository = resolve(import.meta.dir, "../../../../..");
  const recorded = Bun.spawnSync(["git", "show", `${revision}:${test}`], { cwd: repository });
  if (recorded.exitCode !== 0) throw new Error(recorded.stderr.toString());
  const original = recorded.stdout.toString();
  const split = original.indexOf(`async fn ${narrow}(`);
  const wideTest = original.slice(0, split);
  const narrowTest = original.slice(split);
  const wideSource = wideTest.match(/r#"([\s\S]*?)"#/)?.[1];
  const template = narrowTest.match(/r#"([\s\S]*?)"#/)?.[1];
  const rows = [...narrowTest.matchAll(/\("(bool|u8|u16|i32|i64)", "(-?\d+|true)", ValType::I(?:32|64),/g)];
  if (split < 0 || !wideTest.includes(`async fn ${wide}(`) || wideSource === undefined ||
      template === undefined || rows.map((row) => row[1]).join(",") !== "bool,u8,u16,i32,i64") {
    throw new Error("The pinned effect-values tests have an unexpected source shape");
  }
  return [{ id: "wide-u64", selector: wide, source: wideSource }, ...rows.map(([, ty, literal]) => ({
    id: ty,
    selector: narrow,
    source: template.replace(/\{\{|\}\}|\{ty\}|\{literal\}/g, (part) => {
      switch (part) {
        case "{{": return "{";
        case "}}": return "}";
        case "{ty}": return ty;
        case "{literal}": return literal;
        default: throw new Error(`Unexpected Rust format slot ${part}`);
      }
    }),
  }))];
}
