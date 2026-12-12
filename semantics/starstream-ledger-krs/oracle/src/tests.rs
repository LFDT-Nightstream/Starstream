use crate::{common::*, funding, publication, read, submit};
use serde_json::{Value, json};

#[tokio::test]
async fn invalid_numbers_reach_the_native_field_decoder() -> anyhow::Result<()> {
    let key = hex_json(&[0x42; 32]);
    let overflow = json!({"$int": "18446744073709551616"});
    assert_eq!(
        hex::encode(integer_field(1_i128 << 64)?),
        "c249010000000000000000"
    );
    for n in [json!(-1), overflow] {
        let result = publication::evaluate(&json!({
            "publisher": key,
            "request": {"Publish": {"digest": key, "component": hex_json(&[]), "nonce": n, "fee": 0}}
        })).await?;
        assert_eq!(result["refused"]["reason"], "invalid-input", "{result}");
        for field in ["nonce", "amount"] {
            let mut request = json!({"account": key, "nonce": 1, "amount": 1});
            request[field] = n.clone();
            let result = funding::evaluate(&json!({
                "admin": key, "admin_nonce": 0, "signers": [key], "request": {"Fund": request}
            }))
            .await?;
            assert_eq!(result["refused"]["reason"], "invalid-input", "{result}");
        }
    }
    let result = funding::evaluate(&json!({
        "admin": key, "signers": [key],
        "request": {"Fund": {"nonce": 1, "account": hex_json(&[0xaa]), "amount": 1000}}
    }))
    .await?;
    assert_eq!(result["refused"]["reason"], "invalid-input", "{result}");
    Ok(())
}

#[tokio::test]
async fn publication_observes_an_interface_omitted_from_the_request() -> anyhow::Result<()> {
    let mut request: Value = serde_json::from_str(include_str!(
        "../../kink/publication/cases/rpc_get_utxo_wit.json"
    ))?;
    request["Publish"]["rpc"]["Derived"]["instances"] = json!([]);
    let key = hex_json(
        &ed25519_dalek::SigningKey::from_bytes(&[0x42; 32])
            .verifying_key()
            .to_bytes(),
    );
    let reply = publication::evaluate(&json!({
        "publisher": key,
        "request": request,
        "accounts": [[key, {"Balance":{"nonce":0,"balance":1048576}}]],
        "blocks": [{"Funded":{"account":key,"nonce":1,"amount":1048576}}]
    }))
    .await?;
    let interfaces = &reply["cells"]["contracts"][0][1]["Contract"]["interfaces"];
    assert_eq!(interfaces[0]["Instance"]["name"], "counter", "{reply}");
    Ok(())
}

#[tokio::test]
async fn nonce_setup_does_not_publish_the_target() -> anyhow::Result<()> {
    let key = hex_json(&[0x42; 32]);
    let reply = submit::evaluate(&json!({
        "admin": key, "signers": [key], "account_nonces": [[key, 2]],
        "submission": {"Submit": {"digest": hex_json(&[0x99;32]), "nonces": [[key, 2]]}}
    }))
    .await?;
    assert_eq!(reply["refused"]["reason"], "nonce-too-low", "{reply}");
    Ok(())
}

#[tokio::test]
async fn published_history_preserves_spends_and_symbolic_references() -> anyhow::Result<()> {
    let mut transactions: Value =
        serde_json::from_str(include_str!("../../kink/read/cases/rpc-spent-output.json"))?;
    let child = transactions["$map"][1].clone();
    for _ in 0..2 {
        let reply = read::evaluate(&json!({
            "transactions": transactions,
            "request": {"GetTransaction": {"digest": child[0]}}
        }))
        .await?;
        let stored = &reply["cells"]["result"]["Published"]["transaction"]["Contents"];
        assert_eq!(stored["inputs"], child[1]["Contents"]["inputs"], "{reply}");
        let rpc = read::evaluate(&json!({
            "transactions": transactions,
            "request": {"GetRpcInterface": {"reference": child[1]["Contents"]["inputs"][0]}}
        }))
        .await?;
        assert_eq!(rpc["refused"]["reason"], "utxo-not-found", "{rpc}");
        transactions["$map"].as_array_mut().unwrap().reverse();
    }
    transactions["$map"][1][1]["Contents"]["inputs"][0]["Transaction"]["index"] = json!(1);
    let invalid = read::evaluate(&json!({
        "transactions": transactions,
        "request": {"GetRpcInterface": {"reference": child[1]["Contents"]["inputs"][0]}}
    }))
    .await?;
    assert_eq!(invalid["end"], "could-not-apply", "{invalid}");
    Ok(())
}

#[tokio::test]
async fn funding_recipient_is_literal_even_when_no_signing_key_is_known() -> anyhow::Result<()> {
    let admin = hex_json(
        &ed25519_dalek::SigningKey::from_bytes(&[0x42; 32])
            .verifying_key()
            .to_bytes(),
    );
    let request = |key: &[u8; 32]| {
        json!({
            "admin": admin, "signers": [admin], "admin_nonce": 0,
            "request": {"Fund": {"nonce": 1, "account": hex_json(key), "amount": 5}}
        })
    };
    // An encoded identity point is a weak key, even though it has 32 bytes.
    let mut weak = [0u8; 32];
    weak[0] = 1;
    let refused = funding::evaluate(&request(&weak)).await?;
    assert_eq!(refused["refused"]["reason"], "invalid-input", "{refused}");
    let mut seed = [0; 32];
    seed[1] = 1;
    let recipient = ed25519_dalek::SigningKey::from_bytes(&seed)
        .verifying_key()
        .to_bytes();
    let accepted = funding::evaluate(&request(&recipient)).await?;
    assert_eq!(accepted["cells"]["accounts"][0][0], hex_json(&recipient));
    assert_eq!(
        accepted["cells"]["blocks"][0]["Funded"]["account"],
        hex_json(&recipient)
    );
    Ok(())
}
