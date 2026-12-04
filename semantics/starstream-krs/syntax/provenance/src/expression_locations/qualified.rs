use crate::{Error, byte_range, constructors, field_index};
use k_rust::kast::Term;
use krs_ir_levels::DefinitionIr;
use serde_json::{Value, json};
use std::collections::HashMap;

struct Form {
    kind: &'static str,
    names: Vec<usize>,
}

pub(super) struct Observer<'a> {
    qualified: &'a str,
    fields: [usize; 2],
    forms: HashMap<&'a str, Form>,
}

impl<'a> Observer<'a> {
    pub(super) fn from_ir(ir: &'a DefinitionIr) -> Result<Self, Error> {
        let scope = constructors(ir, "Scope")
            .find_map(|(variant, production)| (variant == "Qualified").then_some(production))
            .ok_or("Missing qualified scope constructor")?;
        let prefix = field_index(scope, "prefix").ok_or("Missing qualified prefix")?;
        let rest = field_index(scope, "rest").ok_or("Missing qualified remainder")?;
        let mut forms = HashMap::new();
        for family in ["Expr", "StructConstruction"] {
            for (variant, production) in constructors(ir, family) {
                let (kind, fields): (&str, &[&str]) = match variant {
                    "ConstructorCall" | "ConstructorCallNoArguments" => ("call", &["utxo", "name"]),
                    "QualifiedCall" | "QualifiedCallNoArguments" => ("call", &["prefix", "rest"]),
                    "QualifiedRuntimeCall" | "RuntimeCallWithArguments" => ("runtime", &["name"]),
                    "Raise" | "RaiseNoArguments" => ("raise", &["name"]),
                    "QualifiedEmit" | "QualifiedEmitNoArguments" => ("emit", &["event"]),
                    "StructLiteral" | "EmptyStructLiteral" => ("record", &["name"]),
                    _ => continue,
                };
                let names = fields
                    .iter()
                    .map(|field| {
                        field_index(production, field)
                            .ok_or_else(|| format!("Missing {family}::{variant}.{field}").into())
                    })
                    .collect::<Result<Vec<_>, Error>>()?;
                forms.insert(production.symbol().emitted_name(), Form { kind, names });
            }
        }
        Ok(Self {
            qualified: scope.symbol().emitted_name(),
            fields: [prefix, rest],
            forms,
        })
    }

    pub(super) fn record(
        &self,
        term: &Term,
        expression: bool,
        source: &str,
        path: &mut Vec<usize>,
        observations: &mut Vec<Value>,
    ) -> Result<(), Error> {
        let Term::Apply { label, arguments } = term.unannotated() else {
            return Ok(());
        };
        let (kind, slots) = if let Some(form) = self.forms.get(label.name.as_str()) {
            (form.kind, form.names.as_slice())
        } else if expression && label.name == self.qualified {
            ("read", self.fields.as_slice())
        } else {
            return Ok(());
        };
        let mut components = Vec::new();
        for &index in slots {
            path.push(index);
            self.components(&arguments[index], source, path, &mut components)?;
            path.pop();
        }
        if components.len() > 1 {
            observations.push(json!({
                "kind": kind,
                "components": components,
                "expression": byte_range(term)?,
                "path": path,
            }));
        }
        Ok(())
    }

    fn components(
        &self,
        term: &Term,
        source: &str,
        path: &mut Vec<usize>,
        components: &mut Vec<Value>,
    ) -> Result<(), Error> {
        if let Term::Apply { label, arguments } = term.unannotated()
            && label.name == self.qualified
        {
            for index in self.fields {
                path.push(index);
                self.components(&arguments[index], source, path, components)?;
                path.pop();
            }
        } else {
            let range @ [start, end] = byte_range(term)?;
            let spelling = source
                .get(start..end)
                .ok_or("Invalid qualified identifier range")?;
            components.push(json!({ "spelling": spelling, "range": range, "path": path }));
        }
        Ok(())
    }
}
