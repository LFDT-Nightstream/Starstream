use serde_json::{Value, json};
use starstream_compiler::typecheck::{TypedModuleContents, TypedModuleGraph};
use starstream_compiler::{ModuleGraph, TypecheckOptions, typecheck_modules};
use starstream_types::{AbiType, FileSystem, Type, TypedDefinition, TypedUtxoPart};
use std::path::Path;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn identity(abi: &AbiType, checked: &TypedModuleGraph, root: &Path) -> Result<Value> {
    let owner = checked.module(abi.name.span().context);
    Ok(json!({"module": owner.abs_path.strip_prefix(root)?, "name": abi.name.as_str()}))
}

fn projected_type(ty: &Type, checked: &TypedModuleGraph, root: &Path) -> Result<Value> {
    match ty {
        Type::Abi(abi) => Ok(json!({"abi": identity(abi, checked, root)?})),
        Type::Int(_) | Type::Bool | Type::Unit | Type::UtxoAny => Ok(json!(ty.to_string())),
        Type::Record(record) => Ok(json!({"record": record.fields.iter().map(|field| {
            Ok(json!([field.name.as_str(), projected_type(&field.ty, checked, root)?]))
        }).collect::<Result<Vec<_>>>()?})),
        _ => Err(format!("Type is outside the implementation signature projection: {ty}").into()),
    }
}

fn observe(root: &Path) -> Result<Value> {
    let mut files = FileSystem::new();
    let graph = ModuleGraph::from_workspace(&mut files, root)
        .map_err(|errors| format!("Workspace source graph unavailable: {errors:?}"))?;
    let checked = match typecheck_modules(&graph, TypecheckOptions::default()) {
        Ok(checked) => checked,
        Err(failure) => {
            let diagnostics = failure.errors.into_iter().map(|(module, error)| {
                Ok(json!({"module": graph.module(module).abs_path.strip_prefix(root)?, "code": error.error_code().to_string()}))
            }).collect::<Result<Vec<_>>>()?;
            return Ok(json!({"outcome": "rejected", "diagnostics": diagnostics}));
        }
    };
    let mut methods = Vec::new();
    for module in &checked.modules {
        let TypedModuleContents::Starstream(program) = &module.contents else {
            return Err("Implementation signature projection requires source modules".into());
        };
        for definition in &program.definitions {
            let TypedDefinition::Utxo(utxo) = definition else {
                continue;
            };
            for part in &utxo.parts {
                let TypedUtxoPart::AbiImpl { abi, parts, .. } = part else {
                    continue;
                };
                for method in parts {
                    let parameters = method
                        .ty
                        .params
                        .iter()
                        .map(|param| {
                            Ok(json!([
                                param.name.as_str(),
                                projected_type(&param.ty, &checked, root)?
                            ]))
                        })
                        .collect::<Result<Vec<_>>>()?;
                    methods.push(json!({
                        "module": module.abs_path.strip_prefix(root)?,
                        "utxo": utxo.name.as_str(),
                        "abi": abi.name.as_str(),
                        "method": method.name.as_str(),
                        "parameters": parameters,
                        "result": projected_type(&method.ty.result, &checked, root)?,
                    }));
                }
            }
        }
    }
    Ok(json!({"outcome": "accepted", "methods": methods}))
}

fn main() -> Result<()> {
    for path in std::env::args().skip(1) {
        let root = std::fs::canonicalize(&path)?;
        let observation = observe(&root)
            .unwrap_or_else(|error| json!({"outcome": "unavailable", "reason": error.to_string()}));
        println!("{}", json!({"file": path, "observation": observation}));
    }
    Ok(())
}
