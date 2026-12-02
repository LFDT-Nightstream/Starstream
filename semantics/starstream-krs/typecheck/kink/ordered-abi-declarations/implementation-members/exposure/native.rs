use serde_json::{Value, json};
use starstream_compiler::typecheck::{TypedModuleContents, TypedModuleGraph};
use starstream_compiler::{ModuleGraph, TypecheckOptions, typecheck_modules};
use starstream_types::{
    AbiType, FileSystem, FunctionExport, TypedBlock, TypedDefinition, TypedExprKind,
    TypedStatement, TypedUtxoPart,
};
use std::path::Path;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn abi_identity(abi: &AbiType, checked: &TypedModuleGraph, root: &Path) -> Result<Value> {
    let owner = checked.module(abi.name.span().context);
    Ok(json!({"module": owner.abs_path.strip_prefix(root)?, "name": abi.name.as_str()}))
}

fn yielded_abis(body: &TypedBlock, checked: &TypedModuleGraph, root: &Path) -> Result<Vec<Value>> {
    let mut yields = Vec::new();
    for statement in &body.statements {
        let TypedStatement::Expression(expr) = statement else {
            return Err("Expected a straight-line constructor of yield expressions".into());
        };
        let TypedExprKind::Yield { abis } = &expr.node.kind else {
            return Err("Expected a constructor yield expression".into());
        };
        yields.push(json!(
            abis.iter()
                .map(|abi| abi_identity(abi, checked, root))
                .collect::<Result<Vec<_>>>()?
        ));
    }
    if let Some(expr) = &body.tail_expression {
        let TypedExprKind::Yield { abis } = &expr.node.kind else {
            return Err("Expected a constructor yield tail".into());
        };
        yields.push(json!(
            abis.iter()
                .map(|abi| abi_identity(abi, checked, root))
                .collect::<Result<Vec<_>>>()?
        ));
    }
    Ok(yields)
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
    let mut constructors = Vec::new();
    let mut implementations = Vec::new();
    for module in &checked.modules {
        let id = module.abs_path.strip_prefix(root)?;
        let TypedModuleContents::Starstream(program) = &module.contents else {
            return Err("ABI exposure projection requires source modules".into());
        };
        for definition in &program.definitions {
            let TypedDefinition::Utxo(utxo) = definition else {
                continue;
            };
            for part in &utxo.parts {
                match part {
                    TypedUtxoPart::Function(function)
                        if function.export == Some(FunctionExport::UtxoMain) =>
                    {
                        constructors.push(json!({"module": id, "utxo": utxo.name.as_str(),
                            "name": function.name.as_str(), "yields": yielded_abis(&function.body, &checked, root)?}));
                    }
                    TypedUtxoPart::AbiImpl { abi, parts, .. } => {
                        implementations.push(json!({"module": id, "utxo": utxo.name.as_str(),
                            "abi": abi_identity(abi, &checked, root)?,
                            "method_order": abi.methods.iter().map(|method| method.name.as_str()).collect::<Vec<_>>(),
                            "methods": parts.iter().map(|method| method.name.as_str()).collect::<Vec<_>>(),
                        }));
                    }
                    _ => {}
                }
            }
        }
    }
    Ok(
        json!({"outcome": "accepted", "constructors": constructors, "implementations": implementations}),
    )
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
