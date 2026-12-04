use crate::{Error, byte_range, constructors, field_index};
use k_rust::kast::Term;
use krs_ir::grammar::ProductionAttribute;
use krs_ir_levels::{DefinitionIr, DefinitionSentence};
use serde_json::{Value, json};
use std::collections::HashMap;

pub(super) fn collect(ir: &DefinitionIr, mut term: &Term) -> Result<Vec<Value>, Error> {
    let (_, wrapper) = constructors(ir, "File")
        .find(|(name, _)| *name == "WithShebang")
        .ok_or("Missing SourceFile shebang wrapper")?;
    if let Term::Apply { label, arguments } = term.unannotated()
        && label.name == wrapper.symbol().emitted_name()
    {
        let index = field_index(wrapper, "program").ok_or("Missing wrapped program field")?;
        term = arguments.get(index).ok_or("Expected wrapped program")?;
    }

    let (_, list) = constructors(ir, "ParsedDeclarations")
        .find(|(name, _)| *name == "Cons")
        .ok_or("Missing source declaration list")?;
    let terminator = list
        .attributes()
        .iter()
        .find_map(|attr| match attr {
            ProductionAttribute::ListCons { terminator, .. } => Some(terminator),
            _ => None,
        })
        .ok_or("Missing declaration list terminator identity")?;
    let terminator_label = ir
        .modules()
        .iter()
        .flat_map(|module| module.sentences())
        .find_map(|sentence| match sentence {
            DefinitionSentence::Production(production)
                if production.symbol().id() == terminator =>
            {
                Some(production.symbol().emitted_name())
            }
            _ => None,
        })
        .ok_or("Missing declaration list terminator production")?;

    let declarations: HashMap<_, _> = constructors(ir, "ModuleDeclaration").collect();
    let path_fields = [
        ("ParsedImportNames", "ImportNames"),
        ("ParsedImportNamespace", "ImportNamespace"),
        ("ParsedImportDependency", "ImportDependency"),
    ]
    .into_iter()
    .map(|(parsed, canonical)| {
        let production = declarations
            .get(parsed)
            .or_else(|| declarations.get(canonical))
            .ok_or_else(|| format!("Missing path import declaration {canonical}"))?;
        let field = field_index(production, "path")
            .ok_or_else(|| format!("Missing path field of ModuleDeclaration::{canonical}"))?;
        Ok((production.symbol().emitted_name(), field))
    })
    .collect::<Result<HashMap<_, _>, Error>>()?;

    let mut origins = Vec::new();
    for definition in 0usize.. {
        let Term::Apply { label, arguments } = term.unannotated() else {
            return Err("Expected a declaration list application".into());
        };
        if label.name == terminator_label && arguments.is_empty() {
            break;
        }
        let [head, tail] = arguments.as_slice() else {
            return Err("Expected a declaration and remaining declarations".into());
        };
        if label.name != list.symbol().emitted_name() {
            return Err("Unexpected source declaration list constructor".into());
        }
        if let Term::Apply { label, arguments } = head.unannotated()
            && let Some(index) = path_fields.get(label.name.as_str())
        {
            let path = arguments.get(*index).ok_or("Expected import path token")?;
            origins.push(json!({ "definition": definition, "span": byte_range(path)? }));
        }
        term = tail;
    }
    Ok(origins)
}
