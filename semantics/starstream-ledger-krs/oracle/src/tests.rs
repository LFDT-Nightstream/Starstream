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
async fn skipped_creation_index_survives_late_rejection_and_retry() -> anyhow::Result<()> {
    use ed25519_dalek::SigningKey;
    use http::StatusCode;
    use starstream_ledger::wrpc::bindings::starstream::ledger::{
        account, block, coroutine, transaction, types,
    };
    use starstream_ledger::{
        CoroutineId, Fund, Transaction, TransactionInput, TransactionOutput, coroutine_seed,
    };

    let key = SigningKey::from_bytes(&[0x42; 32]);
    let signer = key.verifying_key().to_bytes();
    let ledger = new_ledger(key.verifying_key(), vec![]);
    let mut client = wrpc_client(&ledger);
    let nonces = [(signer, 1)].into_iter().collect();
    let id = CoroutineId {
        seed: coroutine_seed(&nonces),
        index: 7,
    };
    let fresh = TransactionOutput {
        contract: [0xaa; 32],
        instance: "meter".into(),
        methods: Default::default(),
        storage: Box::new([42]),
        state: vec![],
        input: None,
        coroutine: id,
    };
    let first = Transaction {
        inputs: vec![],
        outputs: vec![fresh.clone()],
        events: vec![],
        proof: Box::new([]),
        nonces,
        required_signers: Default::default(),
    };
    let envelope = |tx| encode_transaction_envelope(std::slice::from_ref(&key), tx);
    assert_eq!(
        post_cose(&ledger, envelope(first.clone())?).await?.0,
        StatusCode::CREATED
    );
    let prefix = block::get_block(&mut client, 1).await?.unwrap();
    let unrelated = SigningKey::from_bytes(&[0x43; 32])
        .verifying_key()
        .to_bytes();
    let funding = encode_fund_envelope(
        std::slice::from_ref(&key),
        Fund {
            nonce: 1,
            account: unrelated,
            amount: 137,
        },
    )?;
    assert_eq!(post_cose(&ledger, funding).await?.0, StatusCode::OK);
    let funded = block::get_block(&mut client, 2).await?.unwrap();
    let reference = TransactionInput::new(first.digest()?, 0);
    let mut next = Transaction {
        inputs: vec![reference.clone()],
        outputs: vec![TransactionOutput {
            input: Some(0),
            storage: Box::new([43]),
            ..fresh
        }],
        nonces: [(signer, 2)].into_iter().collect(),
        ..first.clone()
    };
    let tip = types::CoroutineId::from(id);
    for wrong in [
        CoroutineId { index: 0, ..id },
        CoroutineId {
            seed: [0; 32],
            ..id
        },
    ] {
        next.outputs[0].coroutine = wrong;
        let (status, body) = post_cose(&ledger, envelope(next.clone())?).await?;
        assert_eq!(status, StatusCode::BAD_REQUEST);
        assert_eq!(
            body,
            "output continues input 0 with a different contract, instance or coroutine"
        );
        assert_eq!(block::get_height(&mut client).await?, 2);
        assert_eq!(block::get_block(&mut client, 1).await?.unwrap(), prefix);
        assert_eq!(block::get_block(&mut client, 2).await?.unwrap(), funded);
        assert_eq!(
            account::get_balance(&mut client, &unrelated)
                .await?
                .unwrap(),
            137
        );
        assert_eq!(
            account::get_nonce(&mut client, &unrelated).await?.unwrap(),
            0
        );
        assert_eq!(account::get_nonce(&mut client, &signer).await?.unwrap(), 1);
        assert_eq!(
            account::get_balance(&mut client, &signer).await?.unwrap(),
            0
        );
        assert_eq!(
            TransactionInput::from(coroutine::get_tip(&mut client, &tip).await?.unwrap()),
            reference
        );
        assert!(matches!(
            transaction::get_transaction(&mut client, &next.digest()?).await?,
            Err(types::GetError::NotFound)
        ));
    }
    next.outputs[0].coroutine = id;
    assert_eq!(
        post_cose(&ledger, envelope(next.clone())?).await?.0,
        StatusCode::CREATED
    );
    assert_eq!(block::get_height(&mut client).await?, 3);
    assert_eq!(block::get_block(&mut client, 1).await?.unwrap(), prefix);
    assert_eq!(block::get_block(&mut client, 2).await?.unwrap(), funded);
    assert_eq!(
        account::get_balance(&mut client, &unrelated)
            .await?
            .unwrap(),
        137
    );
    assert_eq!(
        account::get_nonce(&mut client, &unrelated).await?.unwrap(),
        0
    );
    assert_eq!(account::get_nonce(&mut client, &signer).await?.unwrap(), 2);
    assert_eq!(
        TransactionInput::from(coroutine::get_tip(&mut client, &tip).await?.unwrap()),
        TransactionInput::new(next.digest()?, 0)
    );
    for tx in [first, next] {
        assert_eq!(
            Transaction::from(
                transaction::get_transaction(&mut client, &tx.digest()?)
                    .await?
                    .unwrap()
            ),
            tx
        );
    }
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

#[tokio::test]
async fn malformed_publication_preserves_nonce_but_insufficient_funds_consumes_it()
-> anyhow::Result<()> {
    use ed25519_dalek::SigningKey;
    use http::StatusCode;
    use starstream_ledger::wrpc::bindings::starstream::ledger::{
        account, block, contract, types::GetError,
    };
    use starstream_ledger::{Fund, Message, Publish};

    let key = SigningKey::from_bytes(&[0x42; 32]);
    let publisher = key.verifying_key().to_bytes();
    let ledger = new_ledger(key.verifying_key(), vec![]);
    let mut client = wrpc_client(&ledger);
    let fixture: Value = serde_json::from_str(include_str!(
        "../../kink/publication/cases/score-nonce-1.json"
    ))?;
    let digest = parse_bytes32(&fixture["Publish"]["digest"])?;
    let wasm = parse_hex(&fixture["Publish"]["component"])?;
    let publish = |nonce| Publish {
        nonce,
        wasm: wasm.clone().into_boxed_slice(),
    };
    let fund = |nonce, amount| {
        encode_fund_envelope(
            std::slice::from_ref(&key),
            Fund {
                nonce,
                account: publisher,
                amount,
            },
        )
    };
    let signed = encode_publish_envelope(&key, publish(1))?;
    assert_eq!(signed.len(), 10021);

    assert_eq!(post_cose(&ledger, fund(1, 9021)?).await?.0, StatusCode::OK);
    let prefix = block::get_block(&mut client, 1).await?.unwrap();
    check_invalid_field(
        &ledger,
        std::slice::from_ref(&key),
        Message::Publish(publish(1)),
        0,
        integer_field(-1)?,
    )
    .await?;
    assert_eq!(
        account::get_nonce(&mut client, &publisher).await?.unwrap(),
        0
    );
    assert_eq!(
        account::get_balance(&mut client, &publisher)
            .await?
            .unwrap(),
        9021
    );
    assert_eq!(block::get_height(&mut client).await?, 1);
    assert!(matches!(
        contract::get_wasm(&mut client, &digest).await?,
        Err(GetError::NotFound)
    ));

    assert_eq!(
        post_cose(&ledger, signed.clone()).await?.0,
        StatusCode::PAYMENT_REQUIRED
    );
    assert_eq!(
        account::get_nonce(&mut client, &publisher).await?.unwrap(),
        1
    );
    assert_eq!(
        account::get_balance(&mut client, &publisher)
            .await?
            .unwrap(),
        9021
    );
    assert_eq!(block::get_height(&mut client).await?, 1);
    assert!(matches!(
        contract::get_wasm(&mut client, &digest).await?,
        Err(GetError::NotFound)
    ));

    assert_eq!(post_cose(&ledger, fund(2, 1000)?).await?.0, StatusCode::OK);
    assert_eq!(post_cose(&ledger, signed).await?.0, StatusCode::CONFLICT);
    assert_eq!(
        account::get_balance(&mut client, &publisher)
            .await?
            .unwrap(),
        10021
    );
    assert_eq!(block::get_height(&mut client).await?, 2);
    assert_eq!(
        post_cose(&ledger, encode_publish_envelope(&key, publish(2))?)
            .await?
            .0,
        StatusCode::CREATED
    );
    assert_eq!(
        account::get_nonce(&mut client, &publisher).await?.unwrap(),
        2
    );
    assert_eq!(
        account::get_balance(&mut client, &publisher)
            .await?
            .unwrap(),
        0
    );
    assert_eq!(block::get_height(&mut client).await?, 3);
    assert_eq!(block::get_block(&mut client, 1).await?.unwrap(), prefix);
    assert_eq!(
        contract::get_wasm(&mut client, &digest).await?.unwrap(),
        wasm
    );
    Ok(())
}
