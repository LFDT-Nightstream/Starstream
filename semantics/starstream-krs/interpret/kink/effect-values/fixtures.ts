import { resolve } from "node:path";
import { checkout, nativeSource } from "../../../native-revision";

export const revision = checkout;
export const test = "starstream-proving-runtime/tests/effect_values.rs";
const wide = "outer_handler_receives_arguments_and_returns_a_wide_scalar";
const narrow = "handler_results_preserve_scalar_widths_and_signed_bits";

export function readFixtures() {
  const repository = resolve(import.meta.dir, "../../../../..");
  const original = nativeSource(repository, revision, test).toString();
  const split = original.indexOf(`async fn ${narrow}(`);
  const wideTest = original.slice(0, split);
  const narrowTest = original.slice(split);
  const wideSource = wideTest.match(/r#"([\s\S]*?)"#/)?.[1];
  const template = narrowTest.match(/r#"([\s\S]*?)"#/)?.[1];
  const rows = [...narrowTest.matchAll(/\("(bool|u8|u16|i32|i64)", "(-?\d+|true)", ValType::I(?:32|64),/g)];
  if (split < 0 || !wideTest.includes(`async fn ${wide}(`) || wideSource === undefined ||
      template === undefined || rows.map((row) => row[1]).join(",") !== "bool,u8,u16,i32,i64") {
    throw new Error("The effect-values revision's tests have an unexpected source shape");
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
