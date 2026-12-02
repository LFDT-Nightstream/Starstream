//! Native oracle for the ledger wire corpus.

use std::path::PathBuf;

use anyhow::{Context as _, Result};
use minicbor::{Decoder, Encoder};
use starstream_ledger::TransactionInput;
use toml::Value;

fn hex_bytes(value: &Value) -> Vec<u8> {
    hex::decode(value["$hex"].as_str().expect("hex byte string")).expect("valid case hex")
}

fn wire_bytes(value: &Value) -> Option<Vec<u8>> {
    if value.as_str() == Some("Null") {
        None
    } else {
        Some(hex_bytes(&value["Multihash"]["payload"]))
    }
}

fn index(value: &Value) -> i64 {
    value["index"].as_integer().expect("case index")
}

fn typed_reference(value: &Value) -> Result<TransactionInput> {
    if let Some(genesis) = value.get("Genesis") {
        return Ok(TransactionInput::genesis(u32::try_from(index(genesis))?));
    }
    let transaction = &value["Transaction"];
    let digest = hex_bytes(&transaction["digest"])
        .try_into()
        .map_err(|_| anyhow::anyhow!("expected a 32-byte transaction identity"))?;
    Ok(TransactionInput::new(
        digest,
        u32::try_from(index(transaction))?,
    ))
}

fn decode_reference(request: &Value, expected: &Value, accepts: bool) -> Result<()> {
    let mut encoder = Encoder::new(Vec::new());
    encoder.array(2)?;
    match wire_bytes(&request["transaction"]) {
        Some(payload) => {
            encoder.bytes(&payload)?;
        }
        None => {
            encoder.null()?;
        }
    }
    encoder.i64(index(request))?;
    let result = minicbor::decode::<TransactionInput>(encoder.writer());
    if accepts {
        assert_eq!(result?, typed_reference(&expected["Decoded"]["reference"])?);
    } else {
        let error = result.expect_err("native accepted an invalid reference");
        if expected["Refused"]["reason"].as_str() == Some("invalid-transaction-multihash") {
            assert_eq!(
                error.position(),
                Some(1),
                "expected failure at the digest field"
            );
        }
    }
    Ok(())
}

fn encode_reference(request: &Value, expected: &Value, accepts: bool) -> Result<()> {
    let reference = typed_reference(&request["reference"]);
    if !accepts {
        assert!(reference.is_err(), "invalid native reference: {request:?}");
        return Ok(());
    }
    let encoded = minicbor::to_vec(reference?)?;
    let mut decoder = Decoder::new(&encoded);
    assert_eq!(decoder.array()?, Some(2));
    let expected = &expected["Encoded"];
    match wire_bytes(&expected["transaction"]) {
        Some(payload) => assert_eq!(decoder.bytes()?, payload),
        None => decoder.null()?,
    }
    assert_eq!(decoder.u32()?, u32::try_from(index(expected))?);
    assert_eq!(decoder.position(), encoded.len());
    Ok(())
}

#[test]
fn compare_wire_reference_cases() -> Result<()> {
    let directory = PathBuf::from(std::env::var("STARSTREAM_WIRE_CASES")?);
    let mut cases = std::fs::read_dir(directory)?.collect::<std::io::Result<Vec<_>>>()?;
    cases.sort_by_key(std::fs::DirEntry::file_name);
    assert!(!cases.is_empty(), "expected authored wire cases");
    for case in cases {
        let path = case.path();
        let fixture: toml::Table = toml::from_str(&std::fs::read_to_string(&path)?)?;
        let request = &fixture["inputs"]["PGM"];
        let expected = &fixture["expect"]["cells"]["result"];
        let accepts = fixture["expect"]["class"].as_str() == Some("finished");
        let result = if let Some(decode) = request.get("Decode") {
            decode_reference(decode, expected, accepts)
        } else {
            encode_reference(&request["Encode"], expected, accepts)
        };
        result.with_context(|| format!("native reference case {}", path.display()))?;
        println!("verified {}", case.file_name().to_string_lossy());
    }
    Ok(())
}
