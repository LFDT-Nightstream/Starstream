//! Parser occurrences of expression locations in callable and embedded test bodies.

mod compound;
mod members;
mod qualified;

use crate::{Error, byte_range, constructors, field_index, source_sort};
use k_rust::kast::Term;
use krs_exec::Semantics;
use krs_ir::{BuiltinSort, GrammarProductionItemKind};
use krs_ir_levels::{DefinitionIr, DefinitionSentence, DefinitionSortRef};
use serde_json::{Value, json};
use std::collections::{HashMap, HashSet};

#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Selection {
    Atoms,
    Qualified,
    Compound,
}

pub(crate) enum Scope {
    TopLevel,
    Members,
    TopLevelAndMembers,
    Tokens,
    AllBodies,
}

pub(crate) fn observe(
    ir: &DefinitionIr,
    term: &Term,
    source: &str,
    scope: Scope,
    selection: Selection,
    semantics: &mut Semantics,
) -> Result<Vec<Value>, Error> {
    let expression = source_sort(ir, "SourceExpr")?;
    let body = source_sort(ir, "Body")?;
    let arguments = source_sort(ir, "Arguments")?;
    let tuple_elements = source_sort(ir, "TupleElements")?;
    let block_bodied = (selection == Selection::Compound)
        .then(|| source_sort(ir, "BlockBodiedExpr"))
        .transpose()?;
    let radix = source_sort(ir, "RadixInteger")?;
    let mut observer = Observer {
        blocks: HashMap::new(),
        source,
        expression_fields: HashMap::new(),
        contextual_identifiers: constructors(ir, "ContextualIdentifier")
            .map(|(_, production)| production.symbol().emitted_name())
            .collect(),
        radix: None,
        view: match selection {
            Selection::Atoms => View::Atoms,
            Selection::Qualified => View::Qualified(qualified::Observer::from_ir(ir)?),
            Selection::Compound => View::Compound(compound::Observer::from_ir(ir)?),
        },
    };
    for (variant, production) in constructors(ir, "Declaration") {
        if let Some(body) = field_index(production, "body") {
            let name = field_index(production, "name")
                .ok_or_else(|| format!("Expected a name for Declaration::{variant}"))?;
            observer
                .blocks
                .insert(production.symbol().emitted_name(), (name, body));
        }
    }
    for sentence in ir.modules().iter().flat_map(|module| module.sentences()) {
        match sentence {
            DefinitionSentence::Production(production) => {
                let fields = production
                    .items()
                    .iter()
                    .filter_map(|item| match item.kind() {
                        GrammarProductionItemKind::NonTerminal { sort, .. } => Some(
                            sort == &expression
                                || sort == &body
                                || sort == &arguments
                                || sort == &tuple_elements
                                || block_bodied.as_ref() == Some(sort),
                        ),
                        _ => None,
                    })
                    .collect();
                observer
                    .expression_fields
                    .insert(production.symbol().emitted_name(), fields);
            }
            DefinitionSentence::SyntaxSort(sort)
                if radix == DefinitionSortRef::Declared(sort.symbol().id().clone()) =>
            {
                observer.radix = Some(sort.symbol().emitted_name());
            }
            _ => {}
        }
    }
    let mut callables = Vec::new();
    match scope {
        Scope::TopLevel => observer.declarations(term, &mut Vec::new(), &mut callables)?,
        Scope::Members => members::collect(ir, term, &observer, &mut callables, semantics)?,
        Scope::Tokens => members::collect_tokens(ir, term, &observer, &mut callables)?,
        Scope::TopLevelAndMembers | Scope::AllBodies => {
            observer.declarations(term, &mut Vec::new(), &mut callables)?;
            members::collect(ir, term, &observer, &mut callables, semantics)?;
            if matches!(scope, Scope::AllBodies) {
                members::collect_tokens(ir, term, &observer, &mut callables)?;
            }
        }
    }
    Ok(callables)
}

enum View<'a> {
    Atoms,
    Qualified(qualified::Observer<'a>),
    Compound(compound::Observer<'a>),
}

struct Observer<'a> {
    blocks: HashMap<&'a str, (usize, usize)>,
    source: &'a str,
    expression_fields: HashMap<&'a str, Vec<bool>>,
    contextual_identifiers: HashSet<&'a str>,
    radix: Option<&'a str>,
    view: View<'a>,
}

impl Observer<'_> {
    fn declarations(
        &self,
        term: &Term,
        path: &mut Vec<usize>,
        callables: &mut Vec<Value>,
    ) -> Result<(), Error> {
        let Term::Apply { label, arguments } = term.unannotated() else {
            return Ok(());
        };
        if let Some(&(name, body)) = self.blocks.get(label.name.as_str()) {
            let [start, end] = byte_range(&arguments[name])?;
            let owner = self
                .source
                .get(start..end)
                .ok_or("Invalid callable name range")?;
            let mut leaves = Vec::new();
            path.push(body);
            self.leaves(&arguments[body], true, path, &mut leaves)?;
            path.pop();
            callables.push(json!({ "owner": owner, "leaves": leaves }));
        } else {
            for (index, child) in arguments.iter().enumerate() {
                path.push(index);
                self.declarations(child, path, callables)?;
                path.pop();
            }
        }
        Ok(())
    }

    fn leaves(
        &self,
        term: &Term,
        expression: bool,
        path: &mut Vec<usize>,
        leaves: &mut Vec<Value>,
    ) -> Result<(), Error> {
        self.leaves_in_role(term, expression, None, path, leaves)
    }

    fn leaves_in_role(
        &self,
        term: &Term,
        expression: bool,
        observed_as: Option<&'static str>,
        path: &mut Vec<usize>,
        leaves: &mut Vec<Value>,
    ) -> Result<(), Error> {
        match term.unannotated() {
            Term::Token { sort, .. } if expression && matches!(self.view, View::Atoms) => {
                let name = sort.name.as_str();
                let kind = if name == BuiltinSort::Id.k_name() {
                    "name"
                } else if name == BuiltinSort::Int.k_name() || self.radix == Some(name) {
                    "integer"
                } else if name == BuiltinSort::Bool.k_name() {
                    "boolean"
                } else {
                    return Ok(());
                };
                self.record(term, kind, path, leaves)?;
            }
            Term::Apply { label, .. }
                if expression
                    && matches!(self.view, View::Atoms)
                    && self.contextual_identifiers.contains(label.name.as_str()) =>
            {
                self.record(term, "name", path, leaves)?;
            }
            Term::Apply { label, arguments } => {
                let child_observation = match &self.view {
                    View::Atoms => None,
                    View::Qualified(observer) => {
                        observer.record(term, expression, self.source, path, leaves)?;
                        None
                    }
                    View::Compound(observer) => {
                        observer.record(term, expression, observed_as, path, leaves)?
                    }
                };
                let fields = self.expression_fields.get(label.name.as_str());
                for (index, child) in arguments.iter().enumerate() {
                    let is_expression = fields.and_then(|fields| fields.get(index)) == Some(&true);
                    path.push(index);
                    let child_role = child_observation
                        .as_ref()
                        .filter(|observation| observation.index == index)
                        .map(|observation| observation.kind);
                    self.leaves_in_role(child, is_expression, child_role, path, leaves)?;
                    path.pop();
                }
            }
            _ => {}
        }
        Ok(())
    }

    fn record(
        &self,
        term: &Term,
        kind: &str,
        path: &[usize],
        leaves: &mut Vec<Value>,
    ) -> Result<(), Error> {
        let range @ [start, end] = byte_range(term)?;
        let value = self
            .source
            .get(start..end)
            .ok_or("Invalid expression token range")?;
        leaves.push(json!({ "kind": kind, "value": value, "range": range, "path": path }));
        Ok(())
    }
}
