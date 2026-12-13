//! Snapshot the source compiler's diagnostics with stable fixture filenames.

use std::error::Error;
use std::path::{Path, PathBuf};

use super::artifacts::component_wit;
use super::fixture;
use miette::{Diagnostic, GraphicalReportHandler, GraphicalTheme, Report};
use serde_json::{Value, json};
use starstream_compiler::typecheck::TypeErrorKind;
use starstream_compiler::{ImportWasmError, ModuleGraphError, ModuleId, typecheck_modules};

pub(super) use super::fixture::FIXTURE_ROOT;

fn repository() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..")
}

pub(super) fn prebuilt_sha256lib() -> PathBuf {
    fixture::prebuilt_sha256lib(&repository())
}

#[derive(Default)]
struct Rejection {
    diagnostics: Vec<String>,
    message: String,
}

impl Rejection {
    fn push(&mut self, id: String, report: Report) -> Result<(), std::fmt::Error> {
        self.diagnostics.push(id);
        GraphicalReportHandler::new_themed(GraphicalTheme::none())
            .with_links(false)
            .with_width(80)
            .render_report(&mut self.message, report.as_ref())?;
        self.message.push('\n');
        Ok(())
    }

    fn answer(self) -> Value {
        json!({
            "end": "rejected",
            "message": self.message.trim_end(),
            "refused": {"end": "crate::compiler_diagnostic", "reason": self.diagnostics.join("|")},
            "readings": [],
        })
    }
}

fn parse_kind(error: &impl Diagnostic) -> &'static str {
    let label = error
        .labels()
        .into_iter()
        .flatten()
        .find(|label| label.primary());
    match label.as_ref().and_then(|label| label.label()) {
        Some("found end of input") => "unexpected-eof",
        Some("expected ';'") => "missing-statement-semicolon",
        Some(text) if text.starts_with("found ") => "unexpected-token",
        Some(text) if text.starts_with("keyword ") => "reserved-identifier",
        _ => "unclassified",
    }
}

fn wasm_import_kind(error: &ImportWasmError) -> &'static str {
    match error {
        ImportWasmError::DecodeComponent(_) => "decode-component",
        ImportWasmError::DecodeCore(_) => "decode-core",
        ImportWasmError::UntypedCore => "untyped-core",
        ImportWasmError::TypesOnly => "types-only",
        ImportWasmError::Importize(_) => "importize",
    }
}

fn component_kind(message: &str) -> &'static str {
    const KINDS: &[(&str, &str)] = &[
        ("CompileResult::to_component has no wasm", "no-wasm"),
        ("ComponentEncoder::module failed:", "module"),
        (
            "failed to decode library metadata:",
            "library-metadata-decode",
        ),
        (
            "failed to embed library metadata:",
            "library-metadata-embed",
        ),
        ("ComponentEncoder::library failed:", "library-encoder"),
        ("ComponentEncoder::encode failed:", "component-encoder"),
        ("CompositionGraph::encode failed:", "composition-encoder"),
    ];
    KINDS
        .iter()
        .find_map(|(prefix, kind)| message.starts_with(prefix).then_some(*kind))
        .unwrap_or("unclassified")
}

pub(super) enum Observe {
    Typecheck,
    ComponentWit,
}

pub(super) fn load_fixture(inputs: &Value) -> Result<fixture::LoadedFixture, Box<dyn Error>> {
    fixture::load_fixture(inputs, &repository())
}

pub(super) fn evaluate(inputs: &Value, observe: Observe) -> Result<Value, Box<dyn Error>> {
    let root = Path::new(FIXTURE_ROOT);
    let (entry_path, graph) = load_fixture(inputs)?;
    let mut rejected = Rejection::default();
    let graph = match graph {
        Ok(graph) => graph,
        Err(errors) => {
            for error in errors {
                let id = match &error {
                    ModuleGraphError::Io { error, .. }
                        if error.kind() == std::io::ErrorKind::InvalidData =>
                    {
                        "module:invalid-utf8".into()
                    }
                    ModuleGraphError::Io { .. } => "module:read".into(),
                    ModuleGraphError::NonRelativePath { .. } => "module:non-relative-path".into(),
                    ModuleGraphError::UnknownExtension { .. } => "module:unknown-extension".into(),
                    ModuleGraphError::Cycle { .. } => "module:cycle".into(),
                    ModuleGraphError::Parse { source, error } => {
                        let origin = if source.name() == entry_path.to_string_lossy() {
                            "entry"
                        } else {
                            "dependency"
                        };
                        format!("parse:{origin}:{}", parse_kind(error))
                    }
                };
                rejected.push(id, Report::new(error))?;
            }
            return Ok(rejected.answer());
        }
    };
    let entry = graph
        .find_by_path(&entry_path)
        .ok_or("entry fixture missing from the module graph")?;
    let typed = match typecheck_modules(&graph, Default::default()) {
        Ok(program) => program,
        Err(failure) => {
            for (module, error) in failure.errors {
                let origin = origin(module, entry);
                let code = error
                    .code()
                    .ok_or("type error without an error code")?
                    .to_string();
                let id = if let TypeErrorKind::ImportWasm { inner, .. } = &*error {
                    format!("type:{origin}:{code}:{}", wasm_import_kind(inner))
                } else {
                    format!("type:{origin}:{code}")
                };
                rejected.push(
                    id,
                    Report::new(error).with_source_code(graph.source(module)),
                )?;
            }
            return Ok(rejected.answer());
        }
    };

    if matches!(observe, Observe::Typecheck) {
        return Ok(json!({"end": "final", "readings": []}));
    }

    let mut artifacts = serde_json::Map::new();
    for contract in typed.contract_entries() {
        let compiled = starstream_to_wasm::compile_contract(&typed, contract);
        for error in compiled.errors.iter().cloned() {
            let module = error.module.unwrap_or(contract);
            let origin = origin(module, entry);
            rejected.push(
                format!("codegen:{origin}:{}", error.message),
                Report::new(error).with_source_code(graph.source(module)),
            )?;
        }
        if compiled.wasm.is_some() {
            let path = typed.module(contract).abs_path.strip_prefix(root)?;
            let name = path.to_str().ok_or("non-UTF-8 contract path")?;
            match compiled.to_component() {
                Ok(component) => {
                    artifacts.insert(name.into(), json!(component_wit(&component)?));
                }
                Err(report) => {
                    let kind = component_kind(&report.to_string());
                    let origin = origin(contract, entry);
                    rejected.push(format!("component:{origin}:{kind}"), report)?;
                }
            }
        }
    }
    if rejected.diagnostics.is_empty() {
        Ok(json!({"end": "final", "cells": {"wit": artifacts}, "readings": []}))
    } else {
        Ok(rejected.answer())
    }
}

fn origin(module: ModuleId, entry: ModuleId) -> &'static str {
    if module == entry {
        "entry"
    } else {
        "dependency"
    }
}
