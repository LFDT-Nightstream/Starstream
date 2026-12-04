use crate::{Error, byte_range, constructors, field_index};
use k_rust::kast::Term;
use krs_ir_levels::DefinitionIr;
use serde_json::{Value, json};
use std::collections::HashMap;

enum Form {
    Row {
        kind: &'static str,
        operator: Option<&'static str>,
    },
    PostfixCall {
        callee: usize,
    },
    FieldAccess,
    Discard {
        value: usize,
    },
    YieldExpression,
}

pub(super) struct ChildObservation {
    pub index: usize,
    pub kind: &'static str,
}

pub(super) struct Observer<'a> {
    forms: HashMap<&'a str, Form>,
}

impl<'a> Observer<'a> {
    pub(super) fn from_ir(ir: &'a DefinitionIr) -> Result<Self, Error> {
        let mut forms = HashMap::new();
        for family in [
            "Expr",
            "Grouping",
            "TupleSyntax",
            "StructConstruction",
            "BracedBlockSyntax",
            "ConditionalSyntax",
            "MatchSyntax",
            "Block",
            "YieldExpression",
        ] {
            for (variant, production) in constructors(ir, family) {
                let infix = match variant {
                    "Add" => Some("+"),
                    "Subtract" => Some("-"),
                    "Multiply" => Some("*"),
                    "Divide" => Some("/"),
                    "Remainder" => Some("%"),
                    "Equal" => Some("=="),
                    "NotEqual" => Some("!="),
                    "LessThan" => Some("<"),
                    "LessEqual" => Some("<="),
                    "GreaterThan" => Some(">"),
                    "GreaterEqual" => Some(">="),
                    "And" => Some("&&"),
                    "Or" => Some("||"),
                    "ShiftLeft" => Some("<<"),
                    "ShiftRight" => Some(">>"),
                    "BitAnd" => Some("&"),
                    "BitXor" => Some("^"),
                    "BitOr" => Some("|"),
                    _ => None,
                };
                let role = match (family, variant) {
                    ("Expr", "ParsedPostfixCall") => Some(Form::PostfixCall {
                        callee: field_index(production, "callee")
                            .ok_or("Missing ParsedPostfixCall.callee")?,
                    }),
                    ("Expr", "FieldAccess") => Some(Form::FieldAccess),
                    ("Block", "ParsedDiscard" | "ParsedDiscardLast") => Some(Form::Discard {
                        value: field_index(production, "value")
                            .ok_or("Missing parsed discard value")?,
                    }),
                    ("YieldExpression", "YieldNoAbis" | "YieldWithAbis") => {
                        Some(Form::YieldExpression)
                    }
                    _ => None,
                };
                let label = production.symbol().emitted_name();
                if let Some(role) = role {
                    forms.insert(label, role);
                    continue;
                }
                let (kind, operator) = match (family, variant, infix) {
                    ("Expr", _, Some(operator)) => ("binary", Some(operator)),
                    ("Expr", "Negate", _) => ("unary", Some("-")),
                    ("Expr", "Not", _) => ("unary", Some("!")),
                    (
                        "Expr",
                        "Call"
                        | "CallNoArguments"
                        | "ConstructorCall"
                        | "ConstructorCallNoArguments"
                        | "QualifiedCall"
                        | "QualifiedCallNoArguments"
                        | "PostfixCall",
                        _,
                    ) => ("call", None),
                    ("Expr", "MethodCall" | "MethodCallNoArguments", _) => ("method-call", None),
                    (
                        "Expr",
                        "RuntimeCall" | "QualifiedRuntimeCall" | "RuntimeCallWithArguments",
                        _,
                    ) => ("runtime", None),
                    ("Expr", "Raise" | "RaiseNoArguments", _) => ("raise", None),
                    (
                        "Expr",
                        "Emit" | "EmitNoArguments" | "QualifiedEmit" | "QualifiedEmitNoArguments",
                        _,
                    ) => ("emit", None),
                    ("Expr", "Disclose", _) => ("disclose", None),
                    ("Grouping", _, _) => ("grouping", None),
                    ("TupleSyntax", _, _) => ("tuple", None),
                    ("StructConstruction", _, _) => ("record", None),
                    ("BracedBlockSyntax", _, _) => ("block", None),
                    ("ConditionalSyntax", _, _) => ("if", None),
                    ("MatchSyntax", _, _) => ("match", None),
                    ("Block", "BareYield" | "BareYieldThen" | "AbiYield" | "AbiYieldThen", _) => {
                        ("yield-statement", None)
                    }
                    _ => continue,
                };
                forms.insert(label, Form::Row { kind, operator });
            }
        }
        Ok(Self { forms })
    }

    fn form(&self, term: &Term) -> Option<&Form> {
        let Term::Apply { label, .. } = term.unannotated() else {
            return None;
        };
        self.forms.get(label.name.as_str())
    }

    pub(super) fn record(
        &self,
        term: &Term,
        expression: bool,
        observed_as: Option<&'static str>,
        path: &[usize],
        observations: &mut Vec<Value>,
    ) -> Result<Option<ChildObservation>, Error> {
        let Term::Apply { label, arguments } = term.unannotated() else {
            return Ok(None);
        };
        let Some(form) = self.form(term) else {
            return Ok(None);
        };
        let mut child = None;
        let (kind, operator) = match *form {
            Form::Row { kind: "block", .. } if !expression => (None, None),
            Form::Row { kind, operator } => (Some(kind), operator),
            Form::FieldAccess => (Some("field-access"), None),
            Form::YieldExpression => (None, None),
            Form::PostfixCall { callee } => {
                if matches!(self.form(&arguments[callee]), Some(Form::FieldAccess)) {
                    child = Some(ChildObservation {
                        index: callee,
                        kind: "method-head",
                    });
                    (Some("method-call"), None)
                } else {
                    (Some("call"), None)
                }
            }
            Form::Discard { value } => {
                if matches!(self.form(&arguments[value]), Some(Form::YieldExpression)) {
                    child = Some(ChildObservation {
                        index: value,
                        kind: "yield",
                    });
                    (Some("yield-statement"), None)
                } else {
                    (None, None)
                }
            }
        };
        if let Some(kind) = observed_as.or(kind) {
            observations.push(json!({
                "kind": kind, "operator": operator, "range": byte_range(term)?,
                "path": path, "form": label.name,
            }));
        }
        Ok(child)
    }
}
