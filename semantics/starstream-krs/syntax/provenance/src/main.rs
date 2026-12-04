//! Execute the parse facet and retain source locations from k-rust's typed parser.

mod expression_locations;
mod path_imports;

use k_rust::inner::ProgramParser;
use k_rust::k_rust_backend::definition::Admission;
use k_rust::kast::{Sort, Term};
use k_rust::kompile::{ConfigurationAssembler, ProgramGrammar, program_start_position};
use k_rust::provenance::SourceId;
use krs_exec::{Semantics, View};
use krs_ir::{BuiltinSort, GrammarProductionItemKind, ItemKind};
use krs_ir_levels::{DefinitionIr, DefinitionSentence, DefinitionSortRef, ProductionSentence};
use serde_json::{Value, json};
use std::collections::{HashMap, HashSet};
use std::io::{self, Read};

type Error = Box<dyn std::error::Error + Send + Sync>;

fn constructors<'a>(
    ir: &'a DefinitionIr,
    family: &str,
) -> impl Iterator<Item = (&'a str, &'a ProductionSentence)> {
    let scope = format!("enum:{family}");
    ir.modules()
        .iter()
        .flat_map(|module| module.sentences())
        .filter_map(move |sentence| {
            let DefinitionSentence::Production(production) = sentence else {
                return None;
            };
            let item = sentence.item()?;
            (item.item_kind() == ItemKind::Constructor && item.disambiguator() == scope)
                .then(|| (item.item_name(), production))
        })
}

fn constructor_label<'a>(ir: &'a DefinitionIr, family: &str, name: &str) -> Result<&'a str, Error> {
    let mut labels = constructors(ir, family)
        .filter(|(variant, _)| *variant == name)
        .map(|(_, production)| production.symbol().emitted_name());
    labels
        .next()
        .filter(|_| labels.next().is_none())
        .ok_or_else(|| format!("Expected one constructor for {family}::{name}").into())
}

fn field_index(production: &ProductionSentence, name: &str) -> Option<usize> {
    production
        .items()
        .iter()
        .filter_map(|item| match item.kind() {
            GrammarProductionItemKind::NonTerminal { field, .. } => Some(field),
            _ => None,
        })
        .position(|field| field.as_str() == name)
}

struct DeclarationFields {
    kind: &'static str,
    name: usize,
    parameters: Option<usize>,
    signatures: Option<usize>,
}

fn declaration_fields(ir: &DefinitionIr) -> Result<HashMap<&str, DeclarationFields>, Error> {
    let mut fields = HashMap::new();
    for (variant, production) in constructors(ir, "Declaration") {
        let [first, ..] = production.items() else {
            continue;
        };
        let kind = match first.kind() {
            GrammarProductionItemKind::Terminal { text } if text == "script" => "Coordinator",
            GrammarProductionItemKind::Terminal { text } if text == "fn" => "Helper",
            _ => continue,
        };
        let name = field_index(production, "name")
            .ok_or_else(|| format!("Missing name field for Declaration::{variant}"))?;
        let parameters = field_index(production, "parameters");
        fields.insert(
            production.symbol().emitted_name(),
            DeclarationFields {
                kind,
                name,
                parameters,
                signatures: None,
            },
        );
    }
    if fields.is_empty() {
        return Err("No callable declarations in the parse facet".into());
    }
    for (variant, production) in constructors(ir, "AbiDeclaration") {
        let name = field_index(production, "name")
            .ok_or_else(|| format!("Missing name field for AbiDeclaration::{variant}"))?;
        fields.insert(
            production.symbol().emitted_name(),
            DeclarationFields {
                kind: "Abi",
                name,
                parameters: None,
                signatures: field_index(production, "signatures"),
            },
        );
    }
    Ok(fields)
}

fn method_name_fields<'a>(
    ir: &'a DefinitionIr,
    family: &str,
) -> Result<HashMap<&'a str, usize>, Error> {
    constructors(ir, family)
        .filter(|(_, production)| {
            production.items().first().is_some_and(|item| {
                matches!(item.kind(), GrammarProductionItemKind::Terminal { text } if text == "fn")
            })
        })
        .map(|(variant, production)| {
            let name = field_index(production, "name")
                .ok_or_else(|| format!("Missing name field for {family}::{variant}"))?;
            Ok((production.symbol().emitted_name(), name))
        })
        .collect()
}

fn sequence_fields<'a>(
    ir: &'a DefinitionIr,
    family: &str,
    field: &str,
) -> Result<HashMap<&'a str, (usize, Option<usize>)>, Error> {
    constructors(ir, family)
        .map(|(variant, production)| {
            let item = field_index(production, field)
                .ok_or_else(|| format!("Missing {field} field for {family}::{variant}"))?;
            Ok((
                production.symbol().emitted_name(),
                (item, field_index(production, "rest")),
            ))
        })
        .collect()
}

fn source_sort(ir: &DefinitionIr, name: &str) -> Result<DefinitionSortRef, Error> {
    let mut sorts = ir
        .modules()
        .iter()
        .flat_map(|module| module.sentences())
        .filter_map(|sentence| {
            let DefinitionSentence::SyntaxSort(sort) = sentence else {
                return None;
            };
            let symbol = sort.symbol();
            let declaration = symbol.declaration()?;
            (declaration.crate_name() == "starstream_syntax" && declaration.segments() == [name])
                .then(|| DefinitionSortRef::Declared(symbol.id().clone()))
        });
    sorts
        .next()
        .filter(|_| sorts.next().is_none())
        .ok_or_else(|| format!("Expected one source sort {name}").into())
}

struct TailFields<'a> {
    bodies: HashMap<&'a str, Vec<usize>>,
    identifier_constructors: HashSet<&'a str>,
}

impl<'a> TailFields<'a> {
    fn from_ir(ir: &'a DefinitionIr) -> Result<Self, Error> {
        let body = source_sort(ir, "Body")?;
        let identifier = source_sort(ir, "SourceIdentifier")?;
        let sentences = || ir.modules().iter().flat_map(|module| module.sentences());
        let identifier_sorts: HashSet<_> = sentences()
            .filter_map(|sentence| match sentence {
                DefinitionSentence::Subsort(relation) if relation.supersort() == &identifier => {
                    Some(relation.subsort())
                }
                _ => None,
            })
            .chain(std::iter::once(&identifier))
            .collect();
        let mut bodies = HashMap::new();
        let mut identifier_constructors = HashSet::new();
        for sentence in sentences() {
            let DefinitionSentence::Production(production) = sentence else {
                continue;
            };
            let label = production.symbol().emitted_name();
            if identifier_sorts.contains(production.result_sort()) {
                identifier_constructors.insert(label);
            }
            let indices: Vec<_> = production
                .items()
                .iter()
                .filter_map(|item| match item.kind() {
                    GrammarProductionItemKind::NonTerminal { sort, .. } => Some(sort),
                    _ => None,
                })
                .enumerate()
                .filter_map(|(index, sort)| (*sort == body).then_some(index))
                .collect();
            if !indices.is_empty() {
                bodies.insert(label, indices);
            }
        }
        Ok(Self {
            bodies,
            identifier_constructors,
        })
    }

    fn is_bare_identifier_tail(&self, label: &str, index: usize, child: &Term) -> bool {
        self.bodies
            .get(label)
            .is_some_and(|fields| fields.contains(&index))
            && match child.unannotated() {
                Term::Token { sort, .. } => sort.name == BuiltinSort::Id.k_name(),
                Term::Apply { label, .. } => {
                    self.identifier_constructors.contains(label.name.as_str())
                }
                _ => false,
            }
    }
}

#[derive(Clone, Copy)]
struct FormalFields {
    name: usize,
    ty: usize,
    rest: Option<usize>,
}

fn formal_fields(ir: &DefinitionIr) -> Result<HashMap<&str, FormalFields>, Error> {
    ["FormalParameters", "UtxoFormalParameters"]
        .into_iter()
        .flat_map(|family| constructors(ir, family))
        .map(|(variant, production)| {
            let name = field_index(production, "name")
                .ok_or_else(|| format!("Missing name field for {variant}"))?;
            let ty = field_index(production, "ty")
                .ok_or_else(|| format!("Missing type field for {variant}"))?;
            Ok((
                production.symbol().emitted_name(),
                FormalFields {
                    name,
                    ty,
                    rest: field_index(production, "rest"),
                },
            ))
        })
        .collect()
}

type ByteRange = [usize; 2];

#[derive(Default)]
struct FormalOrigins {
    names: Vec<ByteRange>,
    types: Vec<ByteRange>,
}

struct SourceOrigins<'a> {
    negate: &'a str,
    disclose: &'a str,
    located: &'a str,
    located_identifier: &'a str,
    module: String,
    source: &'a str,
    declaration_fields: HashMap<&'a str, DeclarationFields>,
    formal_parameters: HashMap<&'a str, FormalFields>,
    actual_arguments: HashMap<&'a str, (usize, Option<usize>)>,
    call_arguments: HashMap<&'a str, usize>,
    tails: TailFields<'a>,
    resource_identifiers: HashMap<&'a str, usize>,
    abi_signatures: HashMap<&'a str, usize>,
    abi_signature_list: HashMap<&'a str, (usize, Option<usize>)>,
    declarations: Vec<Value>,
}

impl SourceOrigins<'_> {
    fn annotate(&mut self, term: &Term) -> Result<Term, Error> {
        match term.unannotated() {
            Term::Apply { label, arguments } => {
                if let Some(fields) = self.declaration_fields.get(label.name.as_str()) {
                    let [start, end] = byte_range(&arguments[fields.name])?;
                    let name = self
                        .source
                        .get(start..end)
                        .ok_or("Invalid declaration name range")?;
                    let parameters = match fields.parameters {
                        Some(index) => self.parameter_origins(&arguments[index])?,
                        None => Some(FormalOrigins::default()),
                    };
                    let mut declaration = json!({
                        "kind": fields.kind, "name": name, "start": start, "end": end,
                        "declaration": byte_range(term)?,
                        "parameters": parameters.as_ref().map(|formals| &formals.types),
                        "parameterNames": parameters.as_ref().map(|formals| &formals.names),
                    });
                    if fields.kind == "Abi" {
                        let methods = match fields.signatures {
                            Some(index) => self.abi_method_origins(&arguments[index])?,
                            None => Vec::new(),
                        };
                        declaration["methods"] = json!(methods);
                    }
                    self.declarations.push(declaration);
                }
                let call_arguments = self.call_arguments.get(label.name.as_str()).copied();
                let resource_identifier =
                    self.resource_identifiers.get(label.name.as_str()).copied();
                let children = arguments
                    .iter()
                    .enumerate()
                    .map(|(index, child)| {
                        if call_arguments == Some(index) {
                            self.annotate_arguments(child)
                        } else if resource_identifier == Some(index) {
                            self.annotate_term(child, self.located_identifier)
                        } else if label.name == self.negate
                            || self
                                .tails
                                .is_bare_identifier_tail(label.name.as_str(), index, child)
                        {
                            self.annotate_expression(child)
                        } else {
                            self.annotate(child)
                        }
                    })
                    .collect::<Result<_, _>>()?;
                let value = Term::Apply {
                    label: label.clone(),
                    arguments: children,
                };
                if label.name == self.disclose {
                    self.locate(term, value, self.located)
                } else {
                    Ok(value)
                }
            }
            Term::Sequence(items) => Ok(Term::Sequence(self.annotate_children(items)?)),
            atom => Ok(atom.clone()),
        }
    }

    fn annotate_children(&mut self, children: &[Term]) -> Result<Vec<Term>, Error> {
        children.iter().map(|child| self.annotate(child)).collect()
    }

    fn annotate_expression(&mut self, expression: &Term) -> Result<Term, Error> {
        self.annotate_term(expression, self.located)
    }

    fn annotate_term(&mut self, term: &Term, label: &str) -> Result<Term, Error> {
        let value = self.annotate(term)?;
        if matches!(value.unannotated(), Term::Apply { label: existing, .. } if existing.name == label)
        {
            return Ok(value);
        }
        self.locate(term, value, label)
    }

    fn locate(&self, term: &Term, value: Term, label: &str) -> Result<Term, Error> {
        let [start, end] = byte_range(term)?;
        Ok(Term::apply(
            label,
            vec![
                value,
                Term::Token {
                    sort: Sort::new("String"),
                    token: self.module.clone(),
                },
                int_token(start),
                int_token(end),
            ],
        ))
    }

    fn abi_method_origins(&self, signatures: &Term) -> Result<Vec<Value>, Error> {
        let mut signatures = signatures;
        let mut methods = Vec::new();
        loop {
            let (method, rest) = match signatures.unannotated() {
                Term::Apply { label, arguments } => match self
                    .abi_signature_list
                    .get(label.name.as_str())
                {
                    Some(&(head, rest)) => (&arguments[head], rest.map(|rest| &arguments[rest])),
                    None => (signatures, None),
                },
                _ => return Err("Expected a parsed ABI method list".into()),
            };
            if let Term::Apply { label, arguments } = method.unannotated()
                && let Some(&index) = self.abi_signatures.get(label.name.as_str())
            {
                let [start, end] = byte_range(&arguments[index])?;
                let name = self
                    .source
                    .get(start..end)
                    .ok_or("Invalid ABI method name range")?;
                methods.push(json!({ "name": name, "start": start, "end": end }));
            }
            match rest {
                Some(rest) => signatures = rest,
                None => return Ok(methods),
            }
        }
    }

    fn annotate_arguments(&mut self, term: &Term) -> Result<Term, Error> {
        if let Term::Apply { label, arguments } = term.unannotated()
            && let Some(&(value, rest)) = self.actual_arguments.get(label.name.as_str())
        {
            let children = arguments
                .iter()
                .enumerate()
                .map(|(index, child)| {
                    if index == value {
                        self.annotate_expression(child)
                    } else if rest == Some(index) {
                        self.annotate_arguments(child)
                    } else {
                        self.annotate(child)
                    }
                })
                .collect::<Result<_, _>>()?;
            return Ok(Term::Apply {
                label: label.clone(),
                arguments: children,
            });
        }
        self.annotate_expression(term)
    }

    fn parameter_origins(&self, mut term: &Term) -> Result<Option<FormalOrigins>, Error> {
        let mut origins = FormalOrigins::default();
        while let Term::Apply { label, arguments } = term.unannotated() {
            let Some(&FormalFields { name, ty, rest }) =
                self.formal_parameters.get(label.name.as_str())
            else {
                break;
            };
            origins.names.push(byte_range(&arguments[name])?);
            origins.types.push(byte_range(&arguments[ty])?);
            match rest {
                Some(index) => term = &arguments[index],
                None => return Ok(Some(origins)),
            }
        }
        Ok(None)
    }
}

fn byte_range(term: &Term) -> Result<ByteRange, Error> {
    let span = term
        .metadata()
        .and_then(|metadata| metadata.span)
        .ok_or("The parser did not locate the source term")?;
    Ok([span.start, span.end])
}

fn int_token(value: usize) -> Term {
    Term::Token {
        sort: Sort::new("Int"),
        token: value.to_string(),
    }
}

fn run() -> Result<(), Error> {
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    use expression_locations::{Scope, Selection};
    let (ir_file, module, expression_leaves) = match args.as_slice() {
        [ir_file, module] => (ir_file, module, None),
        [ir_file, module, flag] if flag == "--expression-leaves" => (ir_file, module, Some((Scope::TopLevel, Selection::Atoms))),
        [ir_file, module, flag] if flag == "--member-expression-leaves" => (ir_file, module, Some((Scope::Members, Selection::Atoms))),
        [ir_file, module, flag] if flag == "--top-level-and-member-expression-leaves" => {
            (ir_file, module, Some((Scope::TopLevelAndMembers, Selection::Atoms)))
        }
        [ir_file, module, flag] if flag == "--qualified-expression-paths" => {
            (ir_file, module, Some((Scope::TopLevelAndMembers, Selection::Qualified)))
        }
        [ir_file, module, flag] if flag == "--compound-expression-envelopes" => {
            (ir_file, module, Some((Scope::AllBodies, Selection::Compound)))
        }
        [ir_file, module, flag] if flag == "--token-expression-leaves" => {
            (ir_file, module, Some((expression_locations::Scope::Tokens, expression_locations::Selection::Atoms)))
        }
        _ => return Err(
            "Usage: starstream-located-parser <definition-ir.json> <module> [--expression-leaves | --member-expression-leaves | --top-level-and-member-expression-leaves | --qualified-expression-paths | --token-expression-leaves | --compound-expression-envelopes]"
                .into(),
        ),
    };
    let ir: DefinitionIr = krs_ir::json::from_slice(&std::fs::read(ir_file)?)?;
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let mut call_arguments = HashMap::new();
    for (family, names, field) in [
        (
            "Expr",
            &[
                "Call",
                "ConstructorCall",
                "QualifiedCall",
                "MethodCall",
                "RuntimeCallWithArguments",
            ][..],
            "arguments",
        ),
        ("CallSuffix", &["Positional"][..], "values"),
    ] {
        for (variant, production) in constructors(&ir, family) {
            if names.contains(&variant) {
                let field = field_index(production, field)
                    .ok_or_else(|| format!("Missing argument values for {family}::{variant}"))?;
                call_arguments.insert(production.symbol().emitted_name(), field);
            }
        }
    }
    let mut resource_identifiers = method_name_fields(&ir, "Implementation")?;
    for (variant, production) in constructors(&ir, "Member") {
        if matches!(variant, "AbiImpl" | "AbiImplEmpty") {
            let index = field_index(production, "abi")
                .ok_or_else(|| format!("Missing ABI operand for Member::{variant}"))?;
            resource_identifiers.insert(production.symbol().emitted_name(), index);
        }
    }
    let mut annotation = SourceOrigins {
        negate: constructor_label(&ir, "Expr", "Negate")?,
        disclose: constructor_label(&ir, "Expr", "Disclose")?,
        located: constructor_label(&ir, "LocatedSourceExpression", "At")?,
        located_identifier: constructor_label(&ir, "LocatedSourceIdentifier", "At")?,
        module: serde_json::to_string(module)?,
        source: &source,
        declaration_fields: declaration_fields(&ir)?,
        formal_parameters: formal_fields(&ir)?,
        actual_arguments: sequence_fields(&ir, "ActualArguments", "value")?,
        call_arguments,
        tails: TailFields::from_ir(&ir)?,
        resource_identifiers,
        abi_signatures: method_name_fields(&ir, "Signature")?,
        abi_signature_list: sequence_fields(&ir, "SignatureList", "method")?,
        declarations: Vec::new(),
    };
    let mut semantics = Semantics::compile(&ir)?;
    let main = semantics.main_module().to_owned();
    let syntax = semantics.configuration_mut().syntax_module().to_owned();
    let variables = semantics.configuration_mut().variables().clone();
    let grammar =
        ProgramGrammar::new(semantics.frontend_definition()).map_err(|e| e.to_string())?;
    let parser =
        ProgramParser::from_resolved(grammar.resolved(), &syntax).map_err(|e| e.to_string())?;
    let pgm = variables.get("PGM").ok_or("Parser requires a PGM input")?;
    let parsed = parser
        .parse_with_provenance(&program_start_position(pgm), &source, SourceId(0))
        .map_err(|e| format!("{module}: {e}"))?;
    if let Some((scope, selection)) = expression_leaves {
        let observations =
            expression_locations::observe(&ir, parsed.typed_term(), &source, scope, selection, &mut semantics)?;
        println!("{}", json!(observations));
        return Ok(());
    }
    let term = annotation.annotate(parsed.typed_term())?;
    let path_imports = path_imports::collect(&ir, parsed.typed_term())?;

    let mut assembler = ConfigurationAssembler::new(&grammar, main, syntax, &variables);
    assembler.program_term(term).map_err(|e| e.to_string())?;
    let start = assembler.finish().map_err(|e| e.to_string())?;
    let normalized =
        semantics
            .backend_mut()
            .simplify_kore(None, &start.pattern, Admission::Unverified)?;
    let term = semantics.term(normalized)?;
    let View::State(view) = semantics.view(&term)? else {
        return Err("Expected the normalized parser state".into());
    };
    let ast = semantics.encode(&view.value("ast")?, &view.cell_type("ast")?)?;
    println!(
        "{}",
        json!({ "ast": ast, "declarations": annotation.declarations, "pathImports": path_imports })
    );
    Ok(())
}

fn main() -> Result<(), Error> {
    // The KRS CLI runs compilation and evaluation on the same-sized worker stack.
    std::thread::Builder::new()
        .stack_size(64 << 20)
        .spawn(run)?
        .join()
        .map_err(|_| "Located parser worker panicked")?
}
