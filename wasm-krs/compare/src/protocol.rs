use std::collections::BTreeMap;

use serde::{Deserialize, Serialize};

pub const PROTOCOL: &str = "kink-implementation/6";
pub const REFUSED_END: &str = "wasmRefused";

#[derive(Debug, Deserialize)]
pub struct Request {
    pub protocol: String,
    pub inputs: BTreeMap<String, InputValue>,
}

#[derive(Debug, Deserialize)]
pub struct InputValue {
    #[serde(rename = "$text")]
    pub text: String,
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
    pub cells: Option<BTreeMap<String, String>>,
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
    pub fn final_results(results_k: String) -> Self {
        let mut cells = BTreeMap::new();
        cells.insert("results".to_owned(), results_k);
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

    pub fn refused(message: impl Into<String>) -> Self {
        Self {
            end: "rejected",
            readings: Vec::new(),
            cells: None,
            message: Some(message.into()),
            refused: Some(Refused {
                end: REFUSED_END.to_owned(),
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
