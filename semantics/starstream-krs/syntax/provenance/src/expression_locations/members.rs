//! Associate parser occurrence paths with embedded tests and ordered UTXO callables.

use super::{Error, Observer, byte_range, constructors, field_index};
use k_rust::kast::Term;
use krs_exec::{Semantics, Value as KrsValue};
use krs_ir::BuiltinSort;
use krs_ir_levels::{DefinitionIr, ProductionSentence};
use serde_json::{Value, json};
use std::collections::HashMap;

struct CallableFields {
    name: usize,
    body: Option<usize>,
}

impl CallableFields {
    fn read(production: &ProductionSentence) -> Result<Self, Error> {
        Ok(Self {
            name: required(production, "name")?,
            body: field_index(production, "body"),
        })
    }
}

struct ListFields<'a> {
    label: &'a str,
    head: usize,
    rest: usize,
}

impl<'a> ListFields<'a> {
    fn read(ir: &'a DefinitionIr, family: &str, more: &str, head: &str) -> Result<Self, Error> {
        let production = variant(ir, family, more)?;
        Ok(Self {
            label: production.symbol().emitted_name(),
            head: required(production, head)?,
            rest: required(production, "rest")?,
        })
    }

    fn visit<'s>(
        &self,
        mut term: &'s Term,
        path: &mut Vec<usize>,
        mut visit: impl FnMut(&'s Term, &mut Vec<usize>, usize) -> Result<(), Error>,
    ) -> Result<(), Error> {
        let depth = path.len();
        for ordinal in 0.. {
            if let Term::Apply { label, arguments } = term.unannotated()
                && label.name == self.label
            {
                path.push(self.head);
                visit(&arguments[self.head], path, ordinal)?;
                path.pop();
                path.push(self.rest);
                term = &arguments[self.rest];
            } else {
                visit(term, path, ordinal)?;
                break;
            }
        }
        path.truncate(depth);
        Ok(())
    }
}

fn required(production: &ProductionSentence, field: &str) -> Result<usize, Error> {
    field_index(production, field).ok_or_else(|| {
        format!(
            "Missing {field} field in {}",
            production.symbol().emitted_name()
        )
        .into()
    })
}

fn variant<'a>(
    ir: &'a DefinitionIr,
    family: &str,
    name: &str,
) -> Result<&'a ProductionSentence, Error> {
    constructors(ir, family)
        .find_map(|(variant, production)| (variant == name).then_some(production))
        .ok_or_else(|| format!("Missing {family}::{name} source production").into())
}

struct Fields<'a> {
    tests: HashMap<&'a str, (Option<usize>, Option<usize>)>,
    utxo: HashMap<&'a str, (usize, Option<usize>)>,
    public_methods: HashMap<&'a str, CallableFields>,
    functions: HashMap<&'a str, CallableFields>,
    members: ListFields<'a>,
    methods: ListFields<'a>,
    constructor: (&'a str, usize),
    abi_impl: (&'a str, usize, usize),
}

impl<'a> Fields<'a> {
    fn read(ir: &'a DefinitionIr) -> Result<Self, Error> {
        let constructor = variant(ir, "Member", "Constructor")?;
        let abi_impl = variant(ir, "Member", "AbiImpl")?;
        Ok(Self {
            tests: constructors(ir, "TestDeclaration")
                .map(|(_, p)| {
                    (
                        p.symbol().emitted_name(),
                        (field_index(p, "description"), field_index(p, "body")),
                    )
                })
                .collect(),
            utxo: constructors(ir, "Utxo")
                .map(|(_, p)| {
                    Ok((
                        p.symbol().emitted_name(),
                        (required(p, "name")?, field_index(p, "members")),
                    ))
                })
                .collect::<Result<_, Error>>()?,
            public_methods: constructors(ir, "Member")
                .filter(|(_, p)| field_index(p, "name").is_some())
                .map(|(_, p)| Ok((p.symbol().emitted_name(), CallableFields::read(p)?)))
                .collect::<Result<_, Error>>()?,
            functions: constructors(ir, "Implementation")
                .map(|(_, p)| Ok((p.symbol().emitted_name(), CallableFields::read(p)?)))
                .collect::<Result<_, Error>>()?,
            members: ListFields::read(ir, "UtxoMemberList", "More", "member")?,
            methods: ListFields::read(ir, "ImplementationList", "More", "method")?,
            constructor: (
                constructor.symbol().emitted_name(),
                required(constructor, "function")?,
            ),
            abi_impl: (
                abi_impl.symbol().emitted_name(),
                required(abi_impl, "abi")?,
                required(abi_impl, "methods")?,
            ),
        })
    }
}

pub(super) fn collect(
    ir: &DefinitionIr,
    term: &Term,
    observer: &Observer<'_>,
    owners: &mut Vec<Value>,
    semantics: &mut Semantics,
) -> Result<(), Error> {
    let fields = Fields::read(ir)?;
    let mut walk = BodyOwners {
        fields,
        observer,
        test_ordinal: 0,
        utxo_ordinal: 0,
        owners,
        semantics,
    };
    walk.declarations(term, &mut Vec::new())
}

struct TokenFields<'a> {
    declarations: HashMap<&'a str, (usize, Option<usize>)>,
    callbacks: HashMap<&'a str, (&'static str, usize)>,
    functions: HashMap<&'a str, CallableFields>,
    parts: ListFields<'a>,
    methods: ListFields<'a>,
    abi_impl: (&'a str, usize, usize),
}

impl<'a> TokenFields<'a> {
    fn read(ir: &'a DefinitionIr) -> Result<Self, Error> {
        let abi_impl = variant(ir, "Part", "TokenAbiImpl")?;
        Ok(Self {
            declarations: constructors(ir, "Token")
                .map(|(_, production)| {
                    Ok((
                        production.symbol().emitted_name(),
                        (
                            required(production, "name")?,
                            field_index(production, "parts"),
                        ),
                    ))
                })
                .collect::<Result<_, Error>>()?,
            callbacks: [("Mint", "token-mint"), ("Burn", "token-burn")]
                .into_iter()
                .map(|(variant_name, kind)| {
                    let production = variant(ir, "Part", variant_name)?;
                    Ok((
                        production.symbol().emitted_name(),
                        (kind, required(production, "function")?),
                    ))
                })
                .collect::<Result<_, Error>>()?,
            functions: constructors(ir, "Implementation")
                .map(|(_, production)| {
                    Ok((
                        production.symbol().emitted_name(),
                        CallableFields::read(production)?,
                    ))
                })
                .collect::<Result<_, Error>>()?,
            parts: ListFields::read(ir, "Parts", "MoreParts", "part")?,
            methods: ListFields::read(ir, "ImplementationList", "More", "method")?,
            abi_impl: (
                abi_impl.symbol().emitted_name(),
                required(abi_impl, "abi")?,
                required(abi_impl, "methods")?,
            ),
        })
    }
}

pub(super) fn collect_tokens(
    ir: &DefinitionIr,
    term: &Term,
    observer: &Observer<'_>,
    owners: &mut Vec<Value>,
) -> Result<(), Error> {
    TokenOwners {
        fields: TokenFields::read(ir)?,
        observer,
        owners,
        ordinal: 0,
    }
    .declarations(term, &mut Vec::new())
}

struct TokenOwners<'a, 'b> {
    fields: TokenFields<'a>,
    observer: &'b Observer<'a>,
    owners: &'b mut Vec<Value>,
    ordinal: usize,
}

impl TokenOwners<'_, '_> {
    fn declarations(&mut self, term: &Term, path: &mut Vec<usize>) -> Result<(), Error> {
        let Term::Apply { label, arguments } = term.unannotated() else {
            return Ok(());
        };
        if let Some(&(name, parts)) = self.fields.declarations.get(label.name.as_str()) {
            let ordinal = self.ordinal;
            self.ordinal += 1;
            if let Some(index) = parts {
                let token = spelling(self.observer.source, &arguments[name])?;
                path.push(index);
                let fields = &self.fields;
                let observer = self.observer;
                let owners = &mut self.owners;
                fields
                    .parts
                    .visit(&arguments[index], path, |part, path, part_ordinal| {
                        let owner = json!({
                            "token": token, "tokenOrdinal": ordinal, "memberOrdinal": part_ordinal,
                        });
                        observe_token_part(fields, observer, owner, part, path, owners)
                    })?;
                path.pop();
            }
        } else {
            for (index, child) in arguments.iter().enumerate() {
                path.push(index);
                self.declarations(child, path)?;
                path.pop();
            }
        }
        Ok(())
    }
}

fn observe_token_part(
    fields: &TokenFields<'_>,
    observer: &Observer<'_>,
    mut owner: Value,
    term: &Term,
    path: &mut Vec<usize>,
    result: &mut Vec<Value>,
) -> Result<(), Error> {
    let Term::Apply { label, arguments } = term.unannotated() else {
        return Err("Expected a token part application".into());
    };
    if let Some(&(kind, index)) = fields.callbacks.get(label.name.as_str()) {
        owner["kind"] = json!(kind);
        path.push(index);
        result.push(observe_implementation(
            &fields.functions,
            observer,
            owner,
            &arguments[index],
            path,
        )?);
        path.pop();
    } else if label.name == fields.abi_impl.0 {
        let (_, abi, methods) = fields.abi_impl;
        owner["kind"] = json!("token-abi-method");
        owner["abi"] = json!(spelling(observer.source, &arguments[abi])?);
        path.push(methods);
        fields
            .methods
            .visit(&arguments[methods], path, |method, path, ordinal| {
                let mut owner = owner.clone();
                owner["methodOrdinal"] = json!(ordinal);
                result.push(observe_implementation(
                    &fields.functions,
                    observer,
                    owner,
                    method,
                    path,
                )?);
                Ok(())
            })?;
        path.pop();
    } else if let Some(callable) = fields.functions.get(label.name.as_str()) {
        owner["kind"] = json!("token-private-method");
        result.push(observe_callable(
            observer, callable, owner, arguments, path,
        )?);
    }
    Ok(())
}

struct BodyOwners<'a, 'b> {
    fields: Fields<'a>,
    observer: &'b Observer<'a>,
    test_ordinal: usize,
    utxo_ordinal: usize,
    owners: &'b mut Vec<Value>,
    semantics: &'b mut Semantics,
}

impl BodyOwners<'_, '_> {
    fn declarations(&mut self, term: &Term, path: &mut Vec<usize>) -> Result<(), Error> {
        let Term::Apply { label, arguments } = term.unannotated() else {
            return Ok(());
        };
        if let Some(&(description, body)) = self.fields.tests.get(label.name.as_str()) {
            let description = description
                .map(|index| decode_description(self.semantics, &arguments[index]))
                .transpose()?;
            let owner =
                json!({ "kind": "test", "ordinal": self.test_ordinal, "description": description });
            self.test_ordinal += 1;
            self.owners
                .push(observe_body(self.observer, owner, body, arguments, path)?);
        } else if let Some(&(name, members)) = self.fields.utxo.get(label.name.as_str()) {
            let utxo_ordinal = self.utxo_ordinal;
            self.utxo_ordinal += 1;
            if let Some(index) = members {
                let utxo = spelling(self.observer.source, &arguments[name])?;
                path.push(index);
                self.fields
                    .members
                    .visit(&arguments[index], path, |member, path, ordinal| {
                        let context = MemberOwner {
                            utxo,
                            utxo_ordinal,
                            ordinal,
                        };
                        observe_member(
                            &self.fields,
                            self.observer,
                            &context,
                            member,
                            path,
                            self.owners,
                        )
                    })?;
                path.pop();
            }
        } else {
            for (index, child) in arguments.iter().enumerate() {
                path.push(index);
                self.declarations(child, path)?;
                path.pop();
            }
        }
        Ok(())
    }
}

fn decode_description(semantics: &mut Semantics, term: &Term) -> Result<String, Error> {
    let Term::Token { sort, token } = term.unannotated() else {
        return Err("Expected a test description token".into());
    };
    if sort.name == BuiltinSort::String.k_name() {
        return Ok(serde_json::from_str(token)?);
    }
    let token = KrsValue::Token {
        sort: semantics.values().sort(&sort.name)?,
        text: token.clone(),
    };
    let value = semantics.evaluate("crate::quoted::DecodeQuotedSource", vec![("token", token)])?;
    let KrsValue::String(description) = value else {
        return Err("Expected the decoded test description".into());
    };
    Ok(description)
}

fn spelling<'s>(source: &'s str, term: &Term) -> Result<&'s str, Error> {
    let [start, end] = byte_range(term)?;
    source
        .get(start..end)
        .ok_or_else(|| "Invalid callable spelling range".into())
}

fn observe_body(
    observer: &Observer<'_>,
    owner: Value,
    body: Option<usize>,
    arguments: &[Term],
    path: &mut Vec<usize>,
) -> Result<Value, Error> {
    let mut leaves = Vec::new();
    if let Some(index) = body {
        path.push(index);
        observer.leaves(&arguments[index], true, path, &mut leaves)?;
        path.pop();
    }
    Ok(json!({ "owner": owner, "leaves": leaves }))
}

struct MemberOwner<'a> {
    utxo: &'a str,
    utxo_ordinal: usize,
    ordinal: usize,
}

impl MemberOwner<'_> {
    fn fields(&self, kind: &str) -> Value {
        json!({"utxo": self.utxo, "utxoOrdinal": self.utxo_ordinal, "memberOrdinal": self.ordinal, "kind": kind})
    }
}

fn observe_callable(
    observer: &Observer<'_>,
    fields: &CallableFields,
    mut owner: Value,
    arguments: &[Term],
    path: &mut Vec<usize>,
) -> Result<Value, Error> {
    owner["name"] = json!(spelling(observer.source, &arguments[fields.name])?);
    observe_body(observer, owner, fields.body, arguments, path)
}

fn observe_member(
    fields: &Fields<'_>,
    observer: &Observer<'_>,
    owner: &MemberOwner<'_>,
    term: &Term,
    path: &mut Vec<usize>,
    result: &mut Vec<Value>,
) -> Result<(), Error> {
    let Term::Apply { label, arguments } = term.unannotated() else {
        return Err("Expected a UTXO member application".into());
    };
    if label.name == fields.constructor.0 {
        let index = fields.constructor.1;
        path.push(index);
        result.push(observe_implementation(
            &fields.functions,
            observer,
            owner.fields("utxo-constructor"),
            &arguments[index],
            path,
        )?);
        path.pop();
    } else if label.name == fields.abi_impl.0 {
        let (_, abi, methods) = fields.abi_impl;
        let abi = spelling(observer.source, &arguments[abi])?;
        path.push(methods);
        fields
            .methods
            .visit(&arguments[methods], path, |method, path, ordinal| {
                let mut owner = owner.fields("utxo-abi-method");
                owner["abi"] = json!(abi);
                owner["methodOrdinal"] = json!(ordinal);
                result.push(observe_implementation(
                    &fields.functions,
                    observer,
                    owner,
                    method,
                    path,
                )?);
                Ok(())
            })?;
        path.pop();
    } else if let Some(callable) = fields.public_methods.get(label.name.as_str()) {
        result.push(observe_callable(
            observer,
            callable,
            owner.fields("utxo-public-method"),
            arguments,
            path,
        )?);
    } else if let Some(callable) = fields.functions.get(label.name.as_str()) {
        result.push(observe_callable(
            observer,
            callable,
            owner.fields("utxo-private-method"),
            arguments,
            path,
        )?);
    }
    Ok(())
}

fn observe_implementation(
    functions: &HashMap<&str, CallableFields>,
    observer: &Observer<'_>,
    owner: Value,
    term: &Term,
    path: &mut Vec<usize>,
) -> Result<Value, Error> {
    let Term::Apply { label, arguments } = term.unannotated() else {
        return Err("Expected an implementation callable".into());
    };
    let fields = functions
        .get(label.name.as_str())
        .ok_or("Expected a known implementation callable")?;
    observe_callable(observer, fields, owner, arguments, path)
}
