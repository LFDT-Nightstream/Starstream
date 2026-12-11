use anyhow::{Context as _, Result, ensure};
use bytes::Bytes;
use coset::{
    CoseSign1, CoseSignBuilder, CoseSignatureBuilder, HeaderBuilder, TaggedCborSerializable as _,
    iana,
};
use ed25519_dalek::{Signer as _, SigningKey};
use http::{Request, StatusCode, Uri};
use http_body_util::{BodyExt as _, Full};
use serde_json::{Value, json};
use starstream_ledger::client::http::build_fund_request;
use starstream_ledger::cose::{EnvelopeReadError, read_envelope};
use starstream_ledger::{Fund, Message};

use super::{NETWORK, capture_funding, funding_state, score_ledger};

fn sign(payload: Vec<u8>, keys: &[&SigningKey]) -> Result<Vec<u8>> {
    let mut builder = CoseSignBuilder::new().payload(payload);
    for key in keys {
        let protected = HeaderBuilder::new()
            .algorithm(iana::Algorithm::EdDSA)
            .key_id(key.verifying_key().to_bytes().into())
            .build();
        let signer = CoseSignatureBuilder::new().protected(protected).build();
        builder =
            builder.add_created_signature(signer, b"", |data| key.sign(data).to_bytes().into());
    }
    Ok(builder.build().to_tagged_vec()?)
}

pub async fn observe() -> Result<Value> {
    let admin = SigningKey::from_bytes(&[0x42; 32]);
    let other = SigningKey::from_bytes(&[0x43; 32]);
    let account = admin.verifying_key().to_bytes();
    let other_account = other.verifying_key().to_bytes();
    let ledger = score_ledger(&admin).await?;
    let base = Uri::from_static("/");
    let mut seen = Vec::new();
    let seed = capture_funding(&ledger, &base, &admin, 1, 9021, &mut seen).await?;
    ensure!(seed["status"] == 200);
    let before = funding_state(&ledger, account, &seen).await?;
    let absent = funding_state(&ledger, other_account, &seen).await?;
    ensure!(absent["account"].is_null());

    let nonce = 2;
    let amount = 1000;
    let request = build_fund_request(
        &base,
        other.clone(),
        NETWORK,
        Fund {
            account,
            nonce,
            amount,
        },
    )?;
    let (parts, body) = request.into_parts();
    let single = body.collect().await?.to_bytes();
    let payload = CoseSign1::from_tagged_slice(&single)?
        .payload
        .context("missing SDK funding payload")?;
    let multiple = Bytes::from(sign(payload.clone(), &[&admin, &other])?);
    let empty = Bytes::from(sign(payload, &[])?);
    let inputs = [
        (
            single,
            vec![other_account],
            StatusCode::FORBIDDEN,
            format!(
                "signer `{}` is not the admin account",
                hex::encode(other_account)
            ),
        ),
        (
            multiple,
            vec![account, other_account],
            StatusCode::BAD_REQUEST,
            "expected exactly one signer, got 2".to_owned(),
        ),
        (
            empty,
            Vec::new(),
            StatusCode::BAD_REQUEST,
            "envelope must contain at least one signature".to_owned(),
        ),
    ];

    let mut frames = Vec::new();
    for (bytes, keys, expected_status, expected_body) in inputs {
        let signers = match read_envelope(&bytes) {
            Ok((verified, envelope)) => {
                let confirmed: Vec<_> = verified.iter().map(|key| key.to_bytes()).collect();
                ensure!(confirmed == keys && !keys.is_empty());
                ensure!(&*envelope.network == NETWORK);
                let Message::Fund(funding) = envelope.message else {
                    anyhow::bail!("signed request does not decode as funding");
                };
                ensure!(
                    funding.account == account
                        && funding.nonce == nonce
                        && funding.amount == amount
                );
                Some(confirmed.into_iter().map(hex::encode).collect::<Vec<_>>())
            }
            Err(EnvelopeReadError::SignatureMissing) if keys.is_empty() => None,
            Err(error) => return Err(error.into()),
        };
        let request = Request::builder()
            .method(parts.method.clone())
            .uri(parts.uri.clone())
            .header(
                http::header::CONTENT_TYPE,
                parts.headers[http::header::CONTENT_TYPE].clone(),
            )
            .body(Full::new(bytes))?;
        let response = ledger.handle_http(request).await?;
        let status = response.status();
        let body = response.into_body().collect().await?.to_bytes();
        let body = std::str::from_utf8(&body)?;
        ensure!(
            status == expected_status && body == expected_body,
            "{status}: {body}"
        );
        let after = funding_state(&ledger, account, &seen).await?;
        ensure!(before == after);
        ensure!(funding_state(&ledger, other_account, &seen).await? == absent);
        frames.push(json!({
            "account": hex::encode(account), "nonce": nonce, "amount": amount.to_string(),
            "status": status.as_u16(), "body": body, "signers": signers,
            "before": before, "after": after,
        }));
    }
    Ok(json!(frames))
}
