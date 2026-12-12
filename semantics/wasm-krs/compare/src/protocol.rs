use std::collections::BTreeMap;

use serde::{Deserialize, Serialize};
use serde_json::Value;

pub const PROTOCOL: &str = "kink-implementation/6";
pub const DEFAULT_REFUSED_END: &str = "wasmRefused";

#[derive(Debug, Deserialize)]
pub struct Request {
    pub protocol: String,
    pub inputs: BTreeMap<String, InputValue>,
}

#[derive(Debug, Deserialize)]
#[serde(untagged)]
pub enum InputValue {
    TaggedText {
        #[serde(rename = "$text")]
        text: String,
    },
    Plain(String),
}

impl InputValue {
    pub fn as_str(&self) -> &str {
        match self {
            Self::TaggedText { text } | Self::Plain(text) => text,
        }
    }
}

#[derive(Debug, Serialize)]
pub struct Refused {
    pub end: String,
}

#[derive(Debug, Serialize)]
pub struct Answer {
    pub end: &'static str,
    pub readings: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cells: Option<BTreeMap<String, Value>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub refused: Option<Refused>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reason: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub class: Option<String>,
}

impl Answer {
    pub fn final_results(results: Value) -> Self {
        let mut cells = BTreeMap::new();
        cells.insert("results".to_owned(), results);
        Self {
            end: "final",
            readings: Vec::new(),
            cells: Some(cells),
            message: None,
            refused: None,
            reason: None,
            class: None,
        }
    }

    pub fn refused(refused_end: impl Into<String>, message: impl Into<String>) -> Self {
        Self {
            end: "rejected",
            readings: Vec::new(),
            cells: None,
            message: Some(message.into()),
            refused: Some(Refused {
                end: refused_end.into(),
            }),
            reason: None,
            class: None,
        }
    }

    pub fn parse_rejected(message: impl Into<String>) -> Self {
        Self {
            end: "rejected",
            readings: Vec::new(),
            cells: None,
            message: Some(message.into()),
            refused: None,
            reason: None,
            class: None,
        }
    }

    pub fn could_not_apply(class: impl Into<String>, reason: impl Into<String>) -> Self {
        Self {
            end: "could-not-apply",
            readings: Vec::new(),
            cells: None,
            message: None,
            refused: None,
            reason: Some(reason.into()),
            class: Some(class.into()),
        }
    }

    pub fn unavailable(reason: impl Into<String>) -> Self {
        Self {
            end: "unavailable",
            readings: Vec::new(),
            cells: None,
            message: None,
            refused: None,
            reason: Some(reason.into()),
            class: None,
        }
    }
}
