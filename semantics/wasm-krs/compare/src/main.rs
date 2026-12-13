//! `kink-implementation/6` comparator driver for `wasm-krs`.
//!
//! Subcommands:
//! - `wasm-krs-compare wasmtime` — runs Core Wasm + Component Model `.wast` scripts via Wasmtime 51.
//! - `wasm-krs-compare wabt`     — runs Core Wasm `.wast` scripts via WABT (`wast2json` + `spectest-interp`).

mod kfmt;
mod protocol;
mod wabt_runner;
mod wasmtime_runner;

use std::env;
use std::io::{self, BufRead, Read, Write};
use std::process::ExitCode;

use protocol::{Answer, DEFAULT_REFUSED_END, PROTOCOL, Request};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum EngineKind {
    Wasmtime,
    Wabt,
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct CliConfig {
    engine: EngineKind,
    component_model_implements: bool,
    serve_leg: Option<String>,
    refused_end: String,
}

fn parse_args(args: &[String]) -> Result<CliConfig, String> {
    let (engine, engine_name) = match args.first().map(String::as_str) {
        Some("wasmtime") => (EngineKind::Wasmtime, "wasmtime"),
        Some("wabt") => (EngineKind::Wabt, "wabt"),
        other => {
            return Err(format!(
                "usage: wasm-krs-compare <wasmtime|wabt> [--component-model-implements] [--refused-end <name>] [--serve <leg>] (got {other:?})"
            ));
        }
    };
    let mut component_model_implements = false;
    let mut serve_leg: Option<String> = None;
    let mut refused_end = DEFAULT_REFUSED_END.to_owned();
    let mut rest = args.iter().skip(1);
    while let Some(flag) = rest.next() {
        match flag.as_str() {
            "--component-model-implements" if engine == EngineKind::Wasmtime => {
                component_model_implements = true;
            }
            "--serve" => {
                let Some(leg) = rest.next() else {
                    return Err("missing implementation name after --serve".to_owned());
                };
                serve_leg = Some(leg.clone());
            }
            "--refused-end" => {
                let Some(name) = rest.next() else {
                    return Err("missing end name after --refused-end".to_owned());
                };
                if name.is_empty() {
                    return Err("empty end name after --refused-end".to_owned());
                }
                refused_end = name.clone();
            }
            other => {
                if let Some(name) = other.strip_prefix("--refused-end=") {
                    if name.is_empty() {
                        return Err("empty end name after --refused-end=".to_owned());
                    }
                    refused_end = name.to_owned();
                } else {
                    return Err(format!("unknown flag `{other}` for engine `{engine_name}`"));
                }
            }
        }
    }

    Ok(CliConfig {
        engine,
        component_model_implements,
        serve_leg,
        refused_end,
    })
}

fn main() -> ExitCode {
    let args: Vec<String> = env::args().skip(1).collect();
    let config = match parse_args(&args) {
        Ok(cfg) => cfg,
        Err(msg) => {
            eprintln!("{msg}");
            return ExitCode::from(2);
        }
    };

    if let Some(leg) = config.serve_leg.as_deref() {
        let stdin = io::stdin();
        let stdout = io::stdout();
        let mut out = io::BufWriter::new(stdout.lock());
        return serve_io(leg, &config, stdin.lock(), &mut out);
    }

    let mut raw = String::new();
    if let Err(e) = io::stdin().read_to_string(&mut raw) {
        eprintln!("failed to read kink request from stdin: {e}");
        return ExitCode::from(2);
    }

    match handle_request(&raw, &config) {
        Ok(json) => {
            println!("{json}");
            ExitCode::SUCCESS
        }
        Err(msg) => {
            eprintln!("{msg}");
            ExitCode::from(2)
        }
    }
}

fn write_json_line(out: &mut impl Write, value: &serde_json::Value) -> bool {
    let Ok(line) = serde_json::to_string(value) else {
        return false;
    };
    out.write_all(line.as_bytes()).is_ok() && out.write_all(b"\n").is_ok() && out.flush().is_ok()
}

fn serve_io(leg: &str, config: &CliConfig, reader: impl BufRead, out: &mut impl Write) -> ExitCode {
    let handshake = serde_json::json!({
        "serve": "kink-adapter-serve/1",
        "leg": leg,
    });
    if !write_json_line(out, &handshake) {
        return ExitCode::from(2);
    }

    for line in reader.lines() {
        let Ok(line) = line else {
            return ExitCode::from(2);
        };
        if line.trim().is_empty() {
            continue;
        }
        let row = match handle_request(&line, config) {
            Ok(stdout) => serde_json::json!({"row": {"status": 0, "stdout": stdout, "stderr": ""}}),
            Err(stderr) => {
                serde_json::json!({"row": {"status": 2, "stdout": "", "stderr": stderr}})
            }
        };
        if !write_json_line(out, &row) {
            return ExitCode::from(2);
        }
    }
    ExitCode::SUCCESS
}

fn handle_request(raw: &str, config: &CliConfig) -> Result<String, String> {
    let req: Request = serde_json::from_str(raw)
        .map_err(|e| format!("failed to decode kink request JSON: {e}"))?;

    if req.protocol != PROTOCOL {
        return Err(format!(
            "unsupported kink protocol `{}` (expected `{PROTOCOL}`)",
            req.protocol
        ));
    }

    let Some(pgm) = req.inputs.get("pgm").or_else(|| req.inputs.get("PGM")) else {
        return Err("missing required input `pgm`/`PGM` in kink request".to_owned());
    };

    let answer: Answer = match config.engine {
        EngineKind::Wasmtime => wasmtime_runner::run(
            pgm.as_str(),
            config.component_model_implements,
            &config.refused_end,
        ),
        EngineKind::Wabt => wabt_runner::run(pgm.as_str(), &config.refused_end),
    };

    serde_json::to_string(&answer).map_err(|e| format!("failed to serialize kink answer JSON: {e}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Cursor;

    fn strs(items: &[&str]) -> Vec<String> {
        items.iter().map(|s| (*s).to_owned()).collect()
    }

    fn trap_request_json() -> String {
        serde_json::json!({
            "protocol": PROTOCOL,
            "inputs": {
                "pgm": {
                    "$text": "(module (func (export \"boom\") (unreachable))) (invoke \"boom\")"
                }
            }
        })
        .to_string()
    }

    #[test]
    fn parse_args_default_refused_end() {
        let cfg = parse_args(&strs(&["wasmtime"])).expect("valid args");
        assert_eq!(cfg.engine, EngineKind::Wasmtime);
        assert!(!cfg.component_model_implements);
        assert_eq!(cfg.serve_leg, None);
        assert_eq!(cfg.refused_end, DEFAULT_REFUSED_END);
    }

    #[test]
    fn parse_args_custom_refused_end_and_flags() {
        let cfg = parse_args(&strs(&[
            "wasmtime",
            "--component-model-implements",
            "--refused-end",
            "crate::semantics::trapped",
            "--serve",
            "wasmtime",
        ]))
        .expect("valid args");
        assert_eq!(cfg.engine, EngineKind::Wasmtime);
        assert!(cfg.component_model_implements);
        assert_eq!(cfg.serve_leg.as_deref(), Some("wasmtime"));
        assert_eq!(cfg.refused_end, "crate::semantics::trapped");

        let cfg_eq = parse_args(&strs(&["wabt", "--refused-end=crate::semantics::trapped"]))
            .expect("valid equals-form args");
        assert_eq!(cfg_eq.engine, EngineKind::Wabt);
        assert_eq!(cfg_eq.refused_end, "crate::semantics::trapped");
    }

    #[test]
    fn parse_args_rejects_missing_or_empty_refused_end() {
        assert!(parse_args(&strs(&["wasmtime", "--refused-end"])).is_err());
        assert!(parse_args(&strs(&["wasmtime", "--refused-end", ""])).is_err());
        assert!(parse_args(&strs(&["wasmtime", "--refused-end="])).is_err());
    }

    #[test]
    fn single_shot_uses_configured_refused_end() {
        let cfg = parse_args(&strs(&[
            "wasmtime",
            "--refused-end",
            "crate::semantics::trapped",
        ]))
        .expect("valid args");
        let resp_json = handle_request(&trap_request_json(), &cfg).expect("request handled");
        let resp: serde_json::Value = serde_json::from_str(&resp_json).expect("valid JSON");
        assert_eq!(resp["end"], "rejected");
        assert_eq!(resp["refused"]["end"], "crate::semantics::trapped");
    }

    #[test]
    fn serve_mode_uses_configured_refused_end() {
        let cfg = parse_args(&strs(&[
            "wasmtime",
            "--refused-end",
            "crate::semantics::trapped",
            "--serve",
            "wasmtime",
        ]))
        .expect("valid args");
        let input = format!("{}\n", trap_request_json());
        let mut out = Vec::new();
        let code = serve_io("wasmtime", &cfg, Cursor::new(input.as_bytes()), &mut out);
        assert_eq!(code, ExitCode::SUCCESS);

        let lines: Vec<String> = String::from_utf8(out)
            .expect("utf8")
            .lines()
            .map(ToOwned::to_owned)
            .collect();
        assert_eq!(lines.len(), 2);

        let handshake: serde_json::Value = serde_json::from_str(&lines[0]).expect("handshake JSON");
        assert_eq!(handshake["serve"], "kink-adapter-serve/1");
        assert_eq!(handshake["leg"], "wasmtime");

        let row: serde_json::Value = serde_json::from_str(&lines[1]).expect("row JSON");
        assert_eq!(row["row"]["status"], 0);
        let answer: serde_json::Value =
            serde_json::from_str(row["row"]["stdout"].as_str().expect("stdout string"))
                .expect("answer JSON");
        assert_eq!(answer["end"], "rejected");
        assert_eq!(answer["refused"]["end"], "crate::semantics::trapped");
    }
}
