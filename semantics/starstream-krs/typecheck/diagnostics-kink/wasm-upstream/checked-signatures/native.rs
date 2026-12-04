use serde_json::{Value, json};
use starstream_compiler::typecheck::TypedModuleContents;
use starstream_compiler::{ModuleGraph, TypecheckOptions, typecheck_modules};
use starstream_types::{
    EnumVariantKind, FileSystem, FunctionExport, FunctionKind, FunctionType, RecordFieldType, Type,
    TypedDefinition, TypedFunctionDef, TypedFunctionParam, TypedTokenPart, TypedUtxoPart,
};
use std::path::Path;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn fields(fields: &[RecordFieldType]) -> Result<Value> {
    Ok(json!(
        fields
            .iter()
            .map(|field| Ok(json!([field.name.as_str(), shape(&field.ty)?])))
            .collect::<Result<Vec<_>>>()?
    ))
}

fn shape(ty: &Type) -> Result<Value> {
    Ok(match ty {
        Type::Bool => json!("bool"),
        Type::Unit => json!("unit"),
        Type::Int(_) => json!(ty.to_string()),
        Type::UtxoAny => json!("utxo"),
        Type::TokenAny => json!("token"),
        Type::Tuple(types) => {
            json!({"tuple": types.iter().map(shape).collect::<Result<Vec<_>>>()?})
        }
        Type::Record(record) => json!({"record": fields(&record.fields)?}),
        Type::Enum(enumeration) => json!({"enum": enumeration.variants.iter().map(|variant| {
            let payload = match &variant.kind {
                EnumVariantKind::Unit => json!("unit"),
                EnumVariantKind::Tuple(types) => json!({"tuple": types.iter().map(shape).collect::<Result<Vec<_>>>()?}),
                EnumVariantKind::Struct(record) => json!({"record": fields(record)?}),
            };
            Ok(json!([variant.name.as_str(), payload]))
        }).collect::<Result<Vec<_>>>()?}),
        Type::Utxo(utxo) => json!({"utxo": utxo.name}),
        Type::Token(token) => json!({"token": token.name}),
        Type::Abi(abi) if abi == &Type::token() => json!("token"),
        Type::Abi(abi) => json!({"abi": abi.name.as_str()}),
        _ => return Err(format!("signature type is outside the projection: {ty}").into()),
    })
}

fn parameters(formals: &[TypedFunctionParam]) -> Result<Vec<Value>> {
    formals
        .iter()
        .map(|parameter| Ok(json!([parameter.name.as_str(), shape(&parameter.ty)?])))
        .collect()
}

fn signature(owner: Option<&str>, role: &str, name: &str, ty: &FunctionType) -> Result<Value> {
    let parameters = parameters(&ty.params)?;
    Ok(
        json!({"owner": owner, "role": role, "name": name, "parameters": parameters, "result": shape(&ty.result)?}),
    )
}

fn routine(owner: Option<&str>, role: &str, definition: &TypedFunctionDef) -> Result<Value> {
    signature(owner, role, definition.name.as_str(), &definition.ty)
}

fn signatures(definitions: &[TypedDefinition]) -> Result<Value> {
    let mut declarations = Vec::new();
    let mut signatures = Vec::new();
    for definition in definitions {
        match definition {
            TypedDefinition::Function(function) => {
                let role = match function.export {
                    Some(FunctionExport::Script) => "script",
                    None => "helper",
                    _ => return Err("unexpected top-level function export".into()),
                };
                signatures.push(routine(None, role, function)?);
            }
            TypedDefinition::Contract => declarations.push(json!({"kind": "contract"})),
            TypedDefinition::Struct(record) => {
                declarations.push(json!({"kind": "aggregate", "name": record.ty.name.as_str(),
                    "type": shape(&Type::Record(record.ty.clone()))?}));
            }
            TypedDefinition::Enum(enumeration) => {
                declarations.push(
                    json!({"kind": "aggregate", "name": enumeration.ty.name.as_str(),
                    "type": shape(&Type::Enum(enumeration.ty.clone()))?}),
                );
            }
            TypedDefinition::Abi(abi) => {
                let owner = Some(abi.ty.name.as_str());
                declarations.push(json!({"kind": "abi", "name": owner}));
                for declaration in &abi.functions {
                    let role = match declaration.ty.kind {
                        FunctionKind::Normal => "abi-method",
                        FunctionKind::Emit => "abi-event",
                        FunctionKind::Raise => "abi-effect",
                        _ => return Err("unexpected source ABI declaration kind".into()),
                    };
                    signatures.push(signature(
                        owner,
                        role,
                        declaration.name.as_str(),
                        &declaration.ty,
                    )?);
                }
            }
            TypedDefinition::Utxo(utxo) => {
                declarations.push(json!({"kind": "utxo", "name": utxo.name.as_str()}));
                for part in &utxo.parts {
                    if let TypedUtxoPart::AbiImpl { abi, parts, .. } = part {
                        let owner = format!("{}::{}", utxo.name.as_str(), abi.name.as_str());
                        for member in parts {
                            signatures.push(routine(Some(&owner), "utxo-implementation", member)?);
                        }
                    }
                    let TypedUtxoPart::Function(member) = part else {
                        continue;
                    };
                    let role = match member.export {
                        Some(FunctionExport::UtxoMain) => "utxo-main",
                        Some(FunctionExport::UtxoPublic) => "utxo-public",
                        None => "utxo-private",
                        _ => return Err("unexpected UTXO function export".into()),
                    };
                    signatures.push(routine(Some(utxo.name.as_str()), role, member)?);
                }
            }
            TypedDefinition::Token(token) => {
                declarations.push(json!({"kind": "token", "name": token.name.as_str()}));
                for part in &token.parts {
                    if let TypedTokenPart::AbiImpl { abi, parts, .. } = part {
                        if abi != &Type::token() {
                            return Err("unexpected token ABI implementation".into());
                        }
                        for member in parts {
                            let role = match member.name.as_str() {
                                "attach" => "token-attach",
                                "detach" => "token-detach",
                                _ => return Err("unexpected token callback".into()),
                            };
                            signatures.push(routine(Some(token.name.as_str()), role, member)?);
                        }
                    }
                    let TypedTokenPart::Function(member) = part else {
                        continue;
                    };
                    let role = match member.export {
                        Some(FunctionExport::TokenMint) => "token-mint",
                        Some(FunctionExport::TokenBurn) => "token-burn",
                        None => "token-helper",
                        _ => return Err("unexpected token function export".into()),
                    };
                    signatures.push(routine(Some(token.name.as_str()), role, member)?);
                }
            }
            _ => {}
        }
    }
    Ok(json!({"declarations": declarations, "signatures": signatures}))
}

fn observe(path: &Path) -> Result<Value> {
    let mut file_system = FileSystem::new();
    let (graph, _) = ModuleGraph::from_entry(&mut file_system, path)
        .map_err(|error| format!("input graph unavailable: {error:?}"))?;
    match typecheck_modules(&graph, TypecheckOptions { capture_traces: true }) {
        Ok(checked) => {
            let entry = checked
                .modules
                .iter()
                .find(|module| module.abs_path == path)
                .ok_or("entry module missing from checked graph")?;
            let TypedModuleContents::Starstream(program) = &entry.contents else {
                return Err("entry is not a checked Starstream module".into());
            };
            Ok(json!({
                "outcome": "accepted", "facts": signatures(&program.definitions)?,
                "warningsPresent": !checked.warnings.is_empty(),
            }))
        }
        Err(errors) => Ok(json!({
            "outcome": "rejected",
            "codes": errors.errors.iter().map(|(_, error)| error.error_code().to_string()).collect::<Vec<_>>(),
            "warningsPresent": !errors.warnings.is_empty(),
        })),
    }
}

fn observe_workspace(root: &Path) -> Result<Value> {
    let mut file_system = FileSystem::new();
    let graph = ModuleGraph::from_workspace(&mut file_system, root)
        .map_err(|error| format!("workspace graph unavailable: {error:?}"))?;
    match typecheck_modules(&graph, TypecheckOptions::default()) {
        Ok(checked) => {
            let entries = checked
                .contract_entries()
                .map(|id| checked.module(id).abs_path.strip_prefix(root))
                .collect::<std::result::Result<Vec<_>, _>>()?;
            let modules = checked
                .modules
                .iter()
                .map(|module| {
                    let id = module.abs_path.strip_prefix(root)?;
                    let TypedModuleContents::Starstream(program) = &module.contents else {
                        return Err("workspace signature projection requires source modules".into());
                    };
                    Ok(json!({"id": id, "facts": signatures(&program.definitions)?}))
                })
                .collect::<Result<Vec<_>>>()?;
            Ok(json!({
                "outcome": "accepted", "entries": entries, "modules": modules,
                "warningsPresent": !checked.warnings.is_empty(),
            }))
        }
        Err(failed) => {
            let diagnostics = failed
                .errors
                .iter()
                .map(|(id, error)| {
                    let module = graph.module(*id).abs_path.strip_prefix(root)?;
                    Ok(json!({"module": module, "code": error.error_code().to_string()}))
                })
                .collect::<Result<Vec<_>>>()?;
            Ok(json!({
                "outcome": "rejected", "diagnostics": diagnostics,
                "warningsPresent": !failed.warnings.is_empty(),
            }))
        }
    }
}

fn main() -> Result<()> {
    let mut arguments = std::env::args().skip(1).peekable();
    let workspace = arguments.next_if(|name| name == "--workspace").is_some();
    for name in arguments {
        let path = std::fs::canonicalize(&name)?;
        let result = if workspace {
            observe_workspace(&path)
        } else {
            observe(&path)
        };
        let observation = result
            .unwrap_or_else(|error| json!({"outcome": "unavailable", "reason": error.to_string()}));
        println!("{}", json!({"file": name, "observation": observation}));
    }
    Ok(())
}
