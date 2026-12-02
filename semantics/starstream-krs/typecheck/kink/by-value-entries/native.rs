use anyhow::{Result, anyhow, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_proving_runtime::build_component_templates;
use wit_parser::abi::AbiVariant;
use wit_parser::{Handle, Resolve, Type, TypeDefKind, TypeOwner, WorldItem};

#[allow(dead_code)]
mod harness {
    include!(concat!(
        env!("STARSTREAM_PINNED_REPO"),
        "/starstream-proving-runtime/tests/common/compile.rs"
    ));
}

fn declaration_type(resolve: &Resolve, ty: Type) -> Result<Value> {
    Ok(match ty {
        Type::S64 => json!("I64"),
        Type::Id(id) => match &resolve.types[id].kind {
            TypeDefKind::Type(alias) => return declaration_type(resolve, *alias),
            TypeDefKind::Handle(handle) => {
                let (passing, mut resource_id) = match *handle {
                    Handle::Own(id) => ("own", id),
                    Handle::Borrow(id) => ("borrow", id),
                };
                while let TypeDefKind::Type(Type::Id(target)) = resolve.types[resource_id].kind {
                    resource_id = target;
                }
                let resource = &resolve.types[resource_id];
                ensure!(
                    matches!(resource.kind, TypeDefKind::Resource),
                    "expected the handle target to be a WIT resource"
                );
                let interface = match resource.owner {
                    TypeOwner::Interface(interface) => resolve.id_of(interface),
                    _ => None,
                };
                json!({ "ResourceHandle": { "interface": interface, "name": resource.name, "passing": passing } })
            }
            TypeDefKind::Record(record) => {
                let fields = record.fields.iter().map(|field| {
                    Ok(json!({ "name": field.name, "type": declaration_type(resolve, field.ty)? }))
                }).collect::<Result<Vec<_>>>()?;
                json!({ "Record": { "fields": fields } })
            }
            other => return Err(anyhow!("unsupported declaration type: {other:?}")),
        },
        other => return Err(anyhow!("unsupported declaration type: {other:?}")),
    })
}

fn main() -> Result<()> {
    let source_file = std::env::args()
        .nth(1)
        .ok_or_else(|| anyhow!("expected the exact source file"))?;
    let source = std::fs::read_to_string(source_file)?;
    let core = harness::compile_contract(&source);
    ensure!(
        wasmparser::Parser::is_core_wasm(&core),
        "expected the original test's core module"
    );
    let (_, metadata) = wit_component::metadata::decode(&core)?;
    let resolve = &metadata.resolve;
    let (key, item) = resolve.worlds[metadata.world]
        .exports
        .iter()
        .find(|(key, _)| resolve.name_world_key(key) == "helper")
        .ok_or_else(|| anyhow!("helper is absent from native export metadata"))?;
    let WorldItem::Function(function) = item else {
        return Err(anyhow!("expected helper to be a function"));
    };
    let parameters = function
        .params
        .iter()
        .map(|param| {
            Ok(json!({ "name": param.name, "type": declaration_type(resolve, param.ty)? }))
        })
        .collect::<Result<Vec<_>>>()?;
    let result = function
        .result
        .map(|result| declaration_type(resolve, result))
        .transpose()?
        .unwrap_or_else(|| json!("Unit"));
    let canonical = resolve.wasm_signature(AbiVariant::GuestExport, function);
    let mut answer = json!({
            "compiled_source_sha256": hex::encode(Sha256::digest(source.as_bytes())),
            "signature": {
                "export": resolve.name_world_key(key), "parameters": parameters, "result": result,
            },
            "canonical_signature": {
                "indirect_parameters": canonical.indirect_params,
                "return_pointer": canonical.retptr,
                "parameters": canonical.params.iter().map(|ty| format!("{ty:?}")).collect::<Vec<_>>(),
                "results": canonical.results.iter().map(|ty| format!("{ty:?}")).collect::<Vec<_>>(),
            },
    });
    match std::env::args().nth(2).as_deref() {
        Some("declaration") => {}
        Some("template") => {
            // Same call and digest as the original pinned test.
            let templates = build_component_templates(&core, &["helper"], &[0; 32])?;
            let export_fref = templates
                .export_fref("helper")
                .ok_or_else(|| anyhow!("helper has no export template"))?;
            answer["native_template"] = json!({ "prepared": true, "export_fref": export_fref });
        }
        _ => return Err(anyhow!("expected declaration or template mode")),
    }
    println!("{answer}");
    Ok(())
}
