//! Compiler-produced WIT observations for the differential oracle.

use std::collections::BTreeMap;
use wasmtime::bail;
use wasmtime::error::Context as _;

#[derive(Default)]
pub(super) struct TypeSchemas {
    pub(super) records: BTreeMap<String, Vec<String>>,
    pub(super) variants: BTreeMap<String, Vec<String>>,
}

pub(super) fn observed_type_schemas(
    resolve: &wit_parser::Resolve,
    world: wit_parser::WorldId,
) -> wasmtime::Result<TypeSchemas> {
    use wit_parser::{TypeDefKind, WorldItem, WorldKey};

    let mut schemas = TypeSchemas::default();
    for (key, item) in &resolve.worlds[world].imports {
        let (WorldKey::Name(name), WorldItem::Type { id, .. }) = (key, item) else {
            continue;
        };
        let mut definition = &resolve.types[*id];
        while let TypeDefKind::Type(wit_parser::Type::Id(id)) = definition.kind {
            definition = &resolve.types[id];
        }
        match &definition.kind {
            TypeDefKind::Record(record) => {
                let fields = record
                    .fields
                    .iter()
                    .map(|field| {
                        Ok(format!(
                            "{}:{}",
                            field.name,
                            observed_wit_type(resolve, field.ty)?
                        ))
                    })
                    .collect::<wasmtime::Result<_>>()?;
                schemas.records.insert(name.clone(), fields);
            }
            TypeDefKind::Variant(variant) => {
                let cases = variant
                    .cases
                    .iter()
                    .map(|case| match case.ty {
                        Some(ty) => {
                            Ok(format!("{}:{}", case.name, observed_wit_type(resolve, ty)?))
                        }
                        None => Ok(case.name.clone()),
                    })
                    .collect::<wasmtime::Result<_>>()?;
                schemas.variants.insert(name.clone(), cases);
            }
            TypeDefKind::Enum(enumeration) => {
                schemas.variants.insert(
                    name.clone(),
                    enumeration
                        .cases
                        .iter()
                        .map(|case| case.name.clone())
                        .collect(),
                );
            }
            _ => {}
        }
    }
    Ok(schemas)
}

pub(super) fn observed_resource_script_signatures(
    resolve: &wit_parser::Resolve,
    world: wit_parser::WorldId,
) -> wasmtime::Result<BTreeMap<String, Vec<String>>> {
    use wit_parser::{WorldItem, WorldKey};

    let mut signatures = BTreeMap::new();
    for (key, item) in &resolve.worlds[world].exports {
        let (WorldKey::Name(name), WorldItem::Function(function)) = (key, item) else {
            continue;
        };
        let mut types = function
            .params
            .iter()
            .map(|parameter| {
                observed_wit_type(resolve, parameter.ty)
                    .map(|ty| format!("{}:{ty}", parameter.name))
            })
            .collect::<wasmtime::Result<Vec<_>>>()?;
        if !types
            .iter()
            .any(|ty| ty.contains(":borrow:") && ty.ends_with(".utxo"))
        {
            continue;
        }
        let result = function
            .result
            .map(|result| observed_wit_type(resolve, result))
            .transpose()?
            .unwrap_or_else(|| "unit".into());
        types.push(format!("result:{result}"));
        signatures.insert(name.clone(), types);
    }
    Ok(signatures)
}

fn observed_wit_type(
    resolve: &wit_parser::Resolve,
    ty: wit_parser::Type,
) -> wasmtime::Result<String> {
    use wit_parser::{Handle, Type, TypeDefKind, TypeOwner};

    let name = match ty {
        Type::Bool => "bool",
        Type::S32 => "i32",
        Type::S64 => "i64",
        Type::U8 => "u8",
        Type::U16 => "u16",
        Type::U32 => "u32",
        Type::U64 => "u64",
        Type::Id(id) => match &resolve.types[id].kind {
            TypeDefKind::Type(inner) => return observed_wit_type(resolve, *inner),
            TypeDefKind::Handle(handle) => {
                let (ownership, id) = match handle {
                    Handle::Borrow(id) => ("borrow", id),
                    Handle::Own(id) => ("own", id),
                };
                return Ok(format!(
                    "{ownership}:{}",
                    observed_wit_type(resolve, Type::Id(*id))?
                ));
            }
            TypeDefKind::Resource => {
                let definition = &resolve.types[id];
                let TypeOwner::Interface(owner) = definition.owner else {
                    bail!("resource does not belong to an interface");
                };
                let interface = resolve.id_of(owner).context("unnamed resource interface")?;
                let name = definition.name.as_deref().context("unnamed resource")?;
                return Ok(format!("{interface}.{name}"));
            }
            TypeDefKind::Option(inner) => {
                return Ok(format!("option<{}>", observed_wit_type(resolve, *inner)?));
            }
            TypeDefKind::Result(result) => {
                let ok = result
                    .ok
                    .map_or_else(|| Ok("_".to_owned()), |ty| observed_wit_type(resolve, ty))?;
                let err = result
                    .err
                    .map_or_else(|| Ok("_".to_owned()), |ty| observed_wit_type(resolve, ty))?;
                return Ok(format!("result<{ok},{err}>"));
            }
            TypeDefKind::Tuple(tuple) => {
                let members = tuple
                    .types
                    .iter()
                    .map(|ty| observed_wit_type(resolve, *ty))
                    .collect::<wasmtime::Result<Vec<_>>>()?;
                return Ok(format!("tuple<{}>", members.join(",")));
            }
            _ => resolve.types[id].name.as_deref().with_context(|| {
                format!(
                    "unsupported anonymous WIT type {:?}",
                    resolve.types[id].kind
                )
            })?,
        },
        ty => bail!("unsupported observed WIT type {ty:?}"),
    };
    Ok(name.to_owned())
}
