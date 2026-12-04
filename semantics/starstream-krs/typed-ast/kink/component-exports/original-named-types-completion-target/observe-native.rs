//! Read source aggregate labels and the corresponding published component shapes.

use std::{collections::BTreeMap, path::PathBuf};

use serde_json::{Value, json};
use starstream_compiler::{
    ModuleGraph,
    typecheck::{TypedModuleContents, typecheck_modules},
};
use starstream_types::{
    EnumType, EnumVariantKind, FileSystem, RecordFieldType, Type as StarType, TypedDefinition,
};
use wasmtime::error::Context as _;
use wasmtime::{Result, bail, ensure, format_err};

fn checked_record(fields: &[RecordFieldType]) -> Result<Value> {
    let fields = fields
        .iter()
        .map(|field| Ok((field.name.as_str(), checked_shape(&field.ty)?)))
        .collect::<Result<Vec<_>>>()?;
    Ok(json!({ "record": fields }))
}

fn checked_enum(ty: &EnumType) -> Result<Value> {
    if ty.name == "Option" {
        let [inner] = ty.type_args.as_slice() else {
            bail!("unexpected checked Option arguments");
        };
        return Ok(json!({ "option": checked_shape(inner)? }));
    }
    let variants = ty
        .variants
        .iter()
        .map(|variant| {
            let payload = match &variant.kind {
                EnumVariantKind::Unit => None,
                EnumVariantKind::Tuple(fields) => Some(json!({
                    "tuple": fields.iter().map(checked_shape).collect::<Result<Vec<_>>>()?
                })),
                EnumVariantKind::Struct(fields) => Some(checked_record(fields)?),
            };
            Ok((variant.name.as_str(), payload))
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(json!({ "variant": variants }))
}

fn checked_shape(ty: &StarType) -> Result<Value> {
    Ok(match ty {
        StarType::Bool | StarType::Int(_) => json!(ty.to_string()),
        StarType::Tuple(fields) => json!({
            "tuple": fields.iter().map(checked_shape).collect::<Result<Vec<_>>>()?
        }),
        StarType::Record(record) => checked_record(&record.fields)?,
        StarType::Enum(enumeration) => checked_enum(enumeration)?,
        other => bail!("unexpected checked aggregate shape {other:?}"),
    })
}

fn main() -> Result<()> {
    let mut arguments = std::env::args_os().skip(1);
    let path = PathBuf::from(arguments.next().context("missing original source path")?);
    ensure!(arguments.next().is_none(), "unexpected argument");
    let (graph, entry) = ModuleGraph::from_entry(&mut FileSystem::new(), &path)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let TypedModuleContents::Starstream(program) = &typed.module(entry).contents else {
        bail!("selected source has no checked declarations");
    };
    let mut declared = BTreeMap::new();
    for definition in &program.definitions {
        match definition {
            TypedDefinition::Struct(record) => {
                declared.insert(record.ty.name.as_str(), checked_record(&record.ty.fields)?);
            }
            TypedDefinition::Enum(enumeration) => {
                declared.insert(enumeration.ty.name.as_str(), checked_enum(&enumeration.ty)?);
            }
            _ => {}
        }
    }
    let compiled = starstream_to_wasm::compile_contract(&typed, entry);
    ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
    let bytes = compiled
        .to_component()
        .map_err(|error| format_err!("{error:#}"))?;
    let wit_component::DecodedWasm::Component(resolve, world) =
        wit_component::decode(&bytes).map_err(|error| format_err!("{error:#}"))?
    else {
        bail!("expected a decoded component world");
    };
    println!(
        "{}",
        json!({ "declared": declared, "world": world.index(), "wit": resolve })
    );
    Ok(())
}
