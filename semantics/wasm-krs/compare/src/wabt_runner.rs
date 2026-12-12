//! WABT (`wast2json` + `spectest-interp`) comparator for Core Wasm `.wast` scripts.

use std::fs;
use std::process::Command;

use serde::Deserialize;
use wast::parser::{self, ParseBuffer};
use wast::{QuoteWat, Wast, WastDirective, Wat};

use crate::kfmt::{KCoreVal, KResultItem, format_result_list};
use crate::protocol::Answer;

#[derive(Debug, Deserialize)]
struct WastJson {
    commands: Vec<WastJsonCmd>,
}

#[derive(Debug, Deserialize)]
struct WastJsonCmd {
    #[serde(rename = "type")]
    kind: String,
    #[serde(default)]
    expected: Vec<WastJsonVal>,
}

#[derive(Debug, Deserialize)]
struct WastJsonVal {
    #[serde(rename = "type")]
    ty: String,
    value: Option<String>,
}

pub fn run(source: &str, refused_end: &str) -> Answer {
    // The input domain is independent of the tools installed on this host.
    if is_component_source(source) {
        return Answer::could_not_apply("core-only", "WABT only supports Core WebAssembly");
    }
    if !tool_available("wast2json") || !tool_available("spectest-interp") {
        return Answer::unavailable(
            "WABT tools (`wast2json`, `spectest-interp`) not found on PATH",
        );
    }

    let dir = match tempfile::tempdir() {
        Ok(d) => d,
        Err(e) => return Answer::unavailable(format!("failed to create tempdir: {e}")),
    };
    let wast_path = dir.path().join("test.wast");
    let json_path = dir.path().join("test.json");
    if let Err(e) = fs::write(&wast_path, source) {
        return Answer::unavailable(format!("failed to write temp wast file: {e}"));
    }

    let w2j = match Command::new("wast2json")
        .arg("--enable-all")
        .arg(&wast_path)
        .arg("-o")
        .arg(&json_path)
        .output()
    {
        Ok(o) => o,
        Err(e) => return Answer::unavailable(format!("failed to spawn wast2json: {e}")),
    };

    if !w2j.status.success() {
        let msg = combine_output(&w2j.stdout, &w2j.stderr);
        return Answer::parse_rejected(format!("wast2json failed: {msg}"));
    }

    let interp = match Command::new("spectest-interp")
        .arg("--enable-all")
        .arg(&json_path)
        .output()
    {
        Ok(o) => o,
        Err(e) => return Answer::unavailable(format!("failed to spawn spectest-interp: {e}")),
    };

    let out_msg = combine_output(&interp.stdout, &interp.stderr);
    if !interp.status.success() {
        return Answer::refused(refused_end, format!("spectest-interp failed: {out_msg}"));
    }

    let json_text = match fs::read_to_string(&json_path) {
        Ok(s) => s,
        Err(e) => return Answer::unavailable(format!("failed to read wast2json output: {e}")),
    };
    let manifest: WastJson = match serde_json::from_str(&json_text) {
        Ok(m) => m,
        Err(e) => return Answer::unavailable(format!("failed to parse wast2json output: {e}")),
    };

    let mut results = Vec::new();
    for cmd in &manifest.commands {
        match cmd.kind.as_str() {
            "assert_return" => {
                for v in &cmd.expected {
                    match json_val_to_k(v) {
                        Some(kv) => results.push(KResultItem::Core(kv)),
                        None => {
                            return Answer::could_not_apply(
                                "unsupported-value",
                                format!(
                                    "WABT expected value `{}` cannot be mapped to wasm-krs",
                                    v.ty
                                ),
                            );
                        }
                    }
                }
            }
            "action" => {
                // `spectest-interp` does not print return values of bare `(invoke ...)`
                // commands; none of our Core scripts rely on unasserted return values,
                // unless an action returns non-empty results.
            }
            _ => {}
        }
    }

    Answer::final_results(format_result_list(&results))
}

fn is_component_source(source: &str) -> bool {
    if let Ok(buf) = ParseBuffer::new(source)
        && let Ok(wast) = parser::parse::<Wast<'_>>(&buf)
    {
        return wast.directives.iter().any(|d| {
            matches!(
                d,
                WastDirective::Module(
                    QuoteWat::Wat(Wat::Component(_)) | QuoteWat::QuoteComponent(..)
                )
            )
        });
    }
    // Fallback for malformed component `.wat` files that don't parse cleanly.
    let trimmed = strip_leading_comments(source);
    trimmed.starts_with("(component")
}

fn strip_leading_comments(mut s: &str) -> &str {
    loop {
        s = s.trim_start();
        if let Some(rest) = s.strip_prefix(";;") {
            match rest.find('\n') {
                Some(idx) => s = &rest[idx + 1..],
                None => return "",
            }
        } else if let Some(rest) = s.strip_prefix("(;") {
            match rest.find(";)") {
                Some(idx) => s = &rest[idx + 2..],
                None => return "",
            }
        } else {
            return s;
        }
    }
}

fn json_val_to_k(v: &WastJsonVal) -> Option<KCoreVal> {
    match v.ty.as_str() {
        "i32" => Some(KCoreVal::I32(v.value.as_deref()?.parse::<u32>().ok()?)),
        "i64" => Some(KCoreVal::I64(v.value.as_deref()?.parse::<u64>().ok()?)),
        // `wasm-krs` normalizes all non-null core references in `<results>` to
        // `0` and null references to `-1` via `NormalizeCoreResultVal`.
        "funcref" => match v.value.as_deref() {
            Some("null") => Some(KCoreVal::FuncRef(-1)),
            _ => Some(KCoreVal::FuncRef(0)),
        },
        "externref" => match v.value.as_deref() {
            Some("null") => Some(KCoreVal::ExternRef(-1)),
            _ => Some(KCoreVal::ExternRef(0)),
        },
        _ => None,
    }
}

fn tool_available(name: &str) -> bool {
    Command::new(name)
        .arg("--version")
        .output()
        .is_ok_and(|o| o.status.success())
}

fn combine_output(stdout: &[u8], stderr: &[u8]) -> String {
    let out = String::from_utf8_lossy(stdout);
    let err = String::from_utf8_lossy(stderr);
    let combined = match (out.trim(), err.trim()) {
        ("", e) => e.to_owned(),
        (o, "") => o.to_owned(),
        (o, e) => format!("{o} | {e}"),
    };
    combined.replace('\n', " ")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn component_domain_does_not_depend_on_installed_tools() {
        for source in [
            "(component)",
            "(module) (component)",
            ";; comment\n(component",
        ] {
            let answer = run(source, "trapped");
            assert_eq!(answer.end, "could-not-apply");
            assert_eq!(answer.class.as_deref(), Some("core-only"));
        }
        assert!(!is_component_source("(module)"));
    }

    #[test]
    fn json_val_to_k_normalizes_refs() {
        assert_eq!(
            json_val_to_k(&WastJsonVal {
                ty: "funcref".to_owned(),
                value: Some("null".to_owned()),
            }),
            Some(KCoreVal::FuncRef(-1))
        );
        assert_eq!(
            json_val_to_k(&WastJsonVal {
                ty: "funcref".to_owned(),
                value: None,
            }),
            Some(KCoreVal::FuncRef(0))
        );
        assert_eq!(
            json_val_to_k(&WastJsonVal {
                ty: "externref".to_owned(),
                value: Some("null".to_owned()),
            }),
            Some(KCoreVal::ExternRef(-1))
        );
        assert_eq!(
            json_val_to_k(&WastJsonVal {
                ty: "externref".to_owned(),
                value: Some("42".to_owned()),
            }),
            Some(KCoreVal::ExternRef(0))
        );
    }
}
