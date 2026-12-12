//! Native oracle for the Starstream ledger CBOR transaction-reference wire codec.

use serde_json::{Value, json};
use starstream_types::{encode_multihash, parse_multihash};

pub(super) fn evaluate(inputs: &Value) -> Result<Value, Box<dyn std::error::Error>> {
    let request = &inputs["request"];
    let result = if let Some(decode) = request.get("Decode") {
        let index = decode["index"]
            .as_i64()
            .ok_or("expected integer index in Decode request")?;
        let tx = &decode["transaction"];
        if tx == "Null" {
            match u32::try_from(index) {
                Ok(index) => json!({"Decoded": {"reference": {"Genesis": {"index": index}}}}),
                Err(_) => json!({"Refused": {"reason": "invalid-output-index"}}),
            }
        } else if let Some(mh) = tx.get("Multihash") {
            let payload_hex = mh["payload"]["$hex"]
                .as_str()
                .ok_or("expected $hex payload in Multihash")?;
            let payload = hex::decode(payload_hex)?;
            match parse_multihash(&payload) {
                Ok(digest) => match u32::try_from(index) {
                    Ok(index) => json!({"Decoded": {"reference": {"Transaction": {
                        "digest": {"$hex": hex::encode(digest)},
                        "index": index,
                    }}}}),
                    Err(_) => json!({"Refused": {"reason": "invalid-output-index"}}),
                },
                Err(_) => json!({"Refused": {"reason": "invalid-transaction-multihash"}}),
            }
        } else {
            return Err("unexpected WireDigest shape in Decode request".into());
        }
    } else if let Some(encode) = request.get("Encode") {
        let reference = &encode["reference"];
        if let Some(genesis) = reference.get("Genesis") {
            let index = genesis["index"]
                .as_i64()
                .ok_or("expected integer index in Genesis reference")?;
            match u32::try_from(index) {
                Ok(index) => json!({"Encoded": {"transaction": "Null", "index": index}}),
                Err(_) => json!({"Refused": {"reason": "invalid-output-index"}}),
            }
        } else if let Some(tx) = reference.get("Transaction") {
            let digest_hex = tx["digest"]["$hex"]
                .as_str()
                .ok_or("expected $hex digest in Transaction reference")?;
            let digest_bytes = hex::decode(digest_hex)?;
            let index = tx["index"]
                .as_i64()
                .ok_or("expected integer index in Transaction reference")?;
            match <[u8; 32]>::try_from(digest_bytes.as_slice()) {
                Ok(digest) => match u32::try_from(index) {
                    Ok(index) => json!({"Encoded": {
                        "transaction": {"Multihash": {"payload": {"$hex": hex::encode(encode_multihash(&digest))}}},
                        "index": index,
                    }}),
                    Err(_) => json!({"Refused": {"reason": "invalid-output-index"}}),
                },
                Err(_) => json!({"Refused": {"reason": "invalid-transaction-digest"}}),
            }
        } else {
            return Err("unexpected OutputRef shape in Encode request".into());
        }
    } else {
        return Err("expected Decode or Encode request".into());
    };

    if let Some(reason) = result
        .get("Refused")
        .and_then(|refused| refused["reason"].as_str())
    {
        return Ok(json!({
            "end": "rejected",
            "refused": {"end": "crate::wire::refused", "reason": reason},
            "readings": [],
        }));
    }

    Ok(json!({
        "end": "final",
        "cells": {"result": result},
        "readings": [],
    }))
}
