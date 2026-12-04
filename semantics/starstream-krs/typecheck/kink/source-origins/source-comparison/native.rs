use std::error::Error;
use std::path::Path;

use miette::{Diagnostic, LabeledSpan};
use serde_json::{Value, json};
use starstream_compiler::{
    ModuleGraph,
    typecheck::{TypeError, TypeErrorKind},
    typecheck_modules,
};
use starstream_types::{FileSystem, Type, UnaryOp};

fn main() -> Result<(), Box<dyn Error>> {
    let arguments = std::env::args_os().skip(1).collect::<Vec<_>>();
    let [root, entry] = arguments.as_slice() else {
        return Err("Usage: native-origin-oracle <fixture-root> <entry>".into());
    };
    let root = Path::new(root).canonicalize()?;
    let (graph, _) = ModuleGraph::from_entry(&mut FileSystem::new(), Path::new(entry))
        .map_err(|errors| format!("Expected parsed native modules: {errors:?}"))?;
    let mut diagnostics = Vec::new();
    if let Err(failure) = typecheck_modules(&graph, Default::default()) {
        for (id, error) in failure.errors {
            let module = graph.module(id).abs_path.strip_prefix(&root)?;
            let label = error
                .labels()
                .and_then(|mut labels| labels.find(|label| label.primary()))
                .ok_or("Missing native primary label")?;
            let primary = location(module, &label);
            let diagnostic = match &*error {
                TypeErrorKind::UnknownName { .. } => {
                    let code = error.code().ok_or("Missing unknown-name diagnostic code")?;
                    json!({ "reason": "unbound-name", "code": code.to_string(), "primary": primary })
                }
                TypeErrorKind::UnaryMismatch {
                    op: UnaryOp::Negate,
                    found: Type::Int(width),
                } if !width.is_signed() => {
                    json!({ "reason": "unsigned-negation", "primary": primary })
                }
                TypeErrorKind::ArgumentTypeMismatch { position, .. } => {
                    json!({ "reason": "call-argument-type", "primary": primary, "position": position,
                        "parameter": parameter_location(&root, module, &error)? })
                }
                TypeErrorKind::ArityMismatch { expected, found } => {
                    let code = error.code().ok_or("Missing arity diagnostic code")?;
                    json!({ "reason": "call-argument-count", "code": code.to_string(),
                        "expected": expected, "found": found, "primary": primary,
                        "declared": parameter_location(&root, module, &error)? })
                }
                TypeErrorKind::AbiMethodNotFound { .. } => {
                    let code = error.code().ok_or("Missing ABI method diagnostic code")?;
                    json!({ "reason": "abi-method-not-found", "code": code.to_string(), "primary": primary })
                }
                TypeErrorKind::ReturnMismatch { .. } => {
                    let code = error.code().ok_or("Missing return diagnostic code")?;
                    json!({ "reason": "return-mismatch", "code": code.to_string(), "primary": primary })
                }
                _ => return Err(format!("Unexpected checker diagnostic: {error:?}").into()),
            };
            diagnostics.push(diagnostic);
        }
    }
    println!("{}", serde_json::to_string(&diagnostics)?);
    Ok(())
}

fn location(module: &Path, label: &LabeledSpan) -> Value {
    json!({ "module": module, "start": label.offset(), "end": label.offset() + label.len() })
}

fn parameter_location(
    root: &Path,
    caller: &Path,
    error: &TypeError,
) -> Result<Value, Box<dyn Error>> {
    let local = error
        .labels()
        .into_iter()
        .flatten()
        .filter(|label| !label.primary())
        .map(|label| Ok(location(caller, &label)));
    let foreign = error.related().into_iter().flatten().map(|note| {
        let label = note
            .labels()
            .and_then(|mut labels| labels.next())
            .ok_or("Missing advice range")?;
        let source = note
            .source_code()
            .ok_or("Missing advice source")?
            .read_span(label.inner(), 0, 0)?;
        let source = source.name().ok_or("Missing advice module")?;
        Ok(location(Path::new(source).strip_prefix(root)?, &label))
    });
    let locations = local
        .chain(foreign)
        .collect::<Result<Vec<_>, Box<dyn Error>>>()?;
    let [parameter] = locations.as_slice() else {
        return Err("Expected exactly one parameter advice label".into());
    };
    Ok(parameter.clone())
}
