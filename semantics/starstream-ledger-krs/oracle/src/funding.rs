//! Live native oracle for `starstream-ledger-krs:funding`.
//!
//! Seeds a fresh `Ledger` from the case's initial `admin`, `admin_nonce`,
//! `accounts`, and `blocks` via `Ledger::handle_http`, executes the requested
//! `Fund` / `GetAccount` / `GetHeight` / `GetBlock` action through HTTP / wRPC,
//! and reads back the resulting post-state via wRPC.

use std::collections::BTreeSet;
use std::sync::Arc;

use anyhow::{Context as _, anyhow, bail};
use http::StatusCode;
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_ledger::cose::read_envelope;
use starstream_ledger::server::Ledger;
use starstream_ledger::wrpc::bindings::starstream::ledger::{
    account, admin, block, types::GetError,
};
use starstream_ledger::{Fund, Message, Publish, Transaction};

use crate::common::{
    KeyBook, could_not_apply, encode_fund_envelope, encode_publish_envelope,
    encode_transaction_envelope, final_answer, hex_json, new_ledger, parse_bytes32, parse_i128,
    parse_list_entries, parse_map_entries, post_cose, rejected_answer, u64_json, unwrap_variant,
    wrpc_client,
};

/// Minimal valid Wasm Component (empty component: 8 bytes) used to seed prior
/// block heights when a `Funding` case has a prior `Published` block whose
/// Wasm preimage is not part of the funding case inputs.
fn minimal_component_wasm() -> Vec<u8> {
    wasm_encoder::Component::new().finish()
}

pub async fn evaluate(inputs: &Value) -> anyhow::Result<Value> {
    let mut keybook = KeyBook::new();
    let admin_case = parse_bytes32(&inputs["admin"])?;
    let admin_sk = keybook.signing_key(admin_case);
    let admin_vk = admin_sk.verifying_key();

    let target_admin_nonce = if inputs["admin_nonce"].is_null() {
        0
    } else {
        u64::try_from(parse_i128(&inputs["admin_nonce"])?)?
    };

    // Parse initial accounts map and initial blocks list.
    let mut init_accounts: Vec<([u8; 32], u64, u64)> = Vec::new();
    for entry in parse_map_entries(&inputs["accounts"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [key, account] entry"))?;
        let key = parse_bytes32(&pair[0])?;
        let bal = unwrap_variant(&pair[1], "Balance")
            .ok_or_else(|| anyhow!("expected Balance: {}", pair[1]))?;
        let nonce = u64::try_from(parse_i128(&bal["nonce"])?)?;
        let balance = u64::try_from(parse_i128(&bal["balance"])?)?;
        init_accounts.push((key, nonce, balance));
    }

    let init_blocks = parse_list_entries(&inputs["blocks"])?;
    let req = &inputs["request"];

    // Check if the request is GetBlock on a prior Published/Submitted block whose
    // preimage (Wasm or Transaction bytes) is absent from the funding case inputs.
    if let Some(gb) = unwrap_variant(req, "GetBlock") {
        let h = parse_i128(&gb["height"])?;
        if h >= 1 && (h as usize) <= init_blocks.len() {
            let target_block = &init_blocks[(h as usize) - 1];
            if unwrap_variant(target_block, "Published").is_some()
                || unwrap_variant(target_block, "Submitted").is_some()
            {
                return Ok(could_not_apply(
                    "GetBlock targets a prior Published/Submitted block whose COSE preimage is not embedded in the funding case",
                ));
            }
        }
    }

    // Build and seed the live Ledger.
    let ledger = new_ledger(admin_vk, Vec::new());

    // Decide whether we can replay `init_blocks` directly or seed accounts/blocks cleanly.
    // Whenever `init_blocks` only has `Funded` actions matching `init_accounts`, replaying
    // them directly gives exact `blocks`, `accounts`, and `admin_nonce`.
    let all_blocks_are_funded = init_blocks
        .iter()
        .all(|b| unwrap_variant(b, "Funded").is_some());

    let mut tracked_keys: BTreeSet<[u8; 32]> = init_accounts.iter().map(|(k, _, _)| *k).collect();

    if all_blocks_are_funded && !init_blocks.is_empty() {
        for blk in init_blocks {
            let f = unwrap_variant(blk, "Funded").unwrap();
            let acct = parse_bytes32(&f["account"])?;
            let nonce = u64::try_from(parse_i128(&f["nonce"])?)?;
            let amount = u64::try_from(parse_i128(&f["amount"])?)?;
            tracked_keys.insert(acct);
            let real_acct = keybook.verifying_key(acct).to_bytes();
            let env = encode_fund_envelope(
                std::slice::from_ref(&admin_sk),
                Fund {
                    nonce,
                    account: real_acct,
                    amount,
                },
            )?;
            let (st, body) = post_cose(&ledger, env).await?;
            if st != StatusCode::OK {
                bail!("seeding Funded block failed ({st}): {body}");
            }
        }
        // Advance any account transaction nonces if `init_accounts` has nonce > 0
        // WITHOUT pushing a block or debiting balance, by triggering the native
        // ledger's insufficient-balance Publish refusal (which advances last_nonce
        // and rejects with 402 without modifying balance or blocks).
        for (acct, nonce, balance) in &init_accounts {
            if *nonce > 0 {
                let sk = keybook.signing_key(*acct);
                let base_wasm = minimal_component_wasm();
                let want_len = usize::try_from(*balance)
                    .unwrap_or(10_000_000)
                    .saturating_add(16);
                let padded = pad_component_to_envelope_len(&sk, *nonce, base_wasm, want_len)?;
                let env = encode_publish_envelope(
                    &sk,
                    Publish {
                        nonce: *nonce,
                        wasm: padded.into_boxed_slice(),
                    },
                )?;
                let (st, body) = post_cose(&ledger, env).await?;
                if st != StatusCode::PAYMENT_REQUIRED {
                    bail!("seeding account nonce via 402 Publish failed ({st}): {body}");
                }
            }
        }
    } else if !init_blocks.is_empty() {
        // Mixed blocks (e.g., Funded + Published/Submitted) for GetAccount / GetHeight / GetBlock(absent).
        // Replay Funded blocks and use minimal valid Publish/Transaction for Published/Submitted blocks,
        // and ensure `init_accounts` matches exact `(nonce, balance)`!
        let mut current_admin_nonce: u64 = 0;
        let mut next_dummy_nonce: u64 = 1;
        // Track whether we should match exact post-publish account balances.
        for blk in init_blocks {
            if let Some(f) = unwrap_variant(blk, "Funded") {
                let acct = parse_bytes32(&f["account"])?;
                let nonce = u64::try_from(parse_i128(&f["nonce"])?)?;
                let amount = u64::try_from(parse_i128(&f["amount"])?)?;
                tracked_keys.insert(acct);
                current_admin_nonce = nonce;
                let real_acct = keybook.verifying_key(acct).to_bytes();
                let env = encode_fund_envelope(
                    std::slice::from_ref(&admin_sk),
                    Fund {
                        nonce,
                        account: real_acct,
                        amount,
                    },
                )?;
                let (st, body) = post_cose(&ledger, env).await?;
                if st != StatusCode::OK {
                    bail!("seeding Funded block failed ({st}): {body}");
                }
            } else if unwrap_variant(blk, "Published").is_some() {
                // Find the target final balance/nonce of admin if present so we drain the exact fee
                // if balance should be 0, otherwise publish from a throwaway publisher if needed.
                let wasm = minimal_component_wasm();
                let pub_nonce = init_accounts
                    .iter()
                    .find(|(k, _, _)| *k == admin_case)
                    .map(|(_, n, _)| (*n).max(next_dummy_nonce))
                    .unwrap_or(next_dummy_nonce);
                next_dummy_nonce = pub_nonce + 1;
                let desired_bal = init_accounts
                    .iter()
                    .find(|(k, _, _)| *k == admin_case)
                    .map(|(_, _, b)| *b);
                // If admin has balance that differs from desired_bal, pad the wasm custom section
                // so the envelope fee brings admin's balance to exactly `desired_bal`!
                let mut client = wrpc_client(&ledger);
                let cur_bal = account::get_balance(&mut client, &admin_vk.to_bytes())
                    .await
                    .context("get_balance during seeding")?
                    .unwrap_or(0);
                let wasm = if let Some(target_bal) = desired_bal
                    && cur_bal > target_bal
                {
                    let want_fee = (cur_bal - target_bal) as usize;
                    pad_component_to_envelope_len(&admin_sk, pub_nonce, wasm, want_fee)?
                } else {
                    wasm
                };
                let env = encode_publish_envelope(
                    &admin_sk,
                    Publish {
                        nonce: pub_nonce,
                        wasm: wasm.into_boxed_slice(),
                    },
                )?;
                let (st, body) = post_cose(&ledger, env).await?;
                if st != StatusCode::CREATED {
                    bail!("seeding Published block failed ({st}): {body}");
                }
            } else if unwrap_variant(blk, "Submitted").is_some() {
                let tx = Transaction {
                    inputs: Vec::new(),
                    outputs: Vec::new(),
                    events: Vec::new(),
                    proof: Box::new([]),
                    nonces: [(admin_vk.to_bytes(), next_dummy_nonce)]
                        .into_iter()
                        .collect(),
                    required_signers: BTreeSet::new(),
                };
                next_dummy_nonce += 1;
                let env = encode_transaction_envelope(std::slice::from_ref(&admin_sk), tx)?;
                let (st, body) = post_cose(&ledger, env).await?;
                if st != StatusCode::CREATED {
                    bail!("seeding Submitted block failed ({st}): {body}");
                }
            }
        }
        let _ = current_admin_nonce;
    } else if target_admin_nonce > 0 {
        // Seed `admin.last_nonce` without modifying tracked accounts by funding a throwaway key.
        let throwaway = ed25519_dalek::SigningKey::from_bytes(&[0x99; 32]).verifying_key();
        let env = encode_fund_envelope(
            std::slice::from_ref(&admin_sk),
            Fund {
                nonce: target_admin_nonce,
                account: throwaway.to_bytes(),
                amount: 0,
            },
        )?;
        let (st, body) = post_cose(&ledger, env).await?;
        if st != StatusCode::OK {
            bail!("seeding admin_nonce failed ({st}): {body}");
        }
    }

    // Now execute the test request through Ledger::handle_http!
    if let Some(fund) = unwrap_variant(req, "Fund") {
        let signers_raw = parse_list_entries(&inputs["signers"])?;
        let mut signer_keys = Vec::with_capacity(signers_raw.len());
        for s in signers_raw {
            let k = parse_bytes32(s)?;
            signer_keys.push(keybook.signing_key(k));
        }

        // Native Fund struct requires 32-byte account, u64 nonce, u64 amount.
        // If any of those fail width bounds, check whether signer count check comes first!
        // In KRS funding.rs:
        //   1. list::size(signers) != 1 -> invalid_signer_count
        //   2. !ValidFunding(account, nonce, amount) -> invalid_input
        //   3. signer != admin -> not_admin
        //   4. nonce <= previous -> nonce_too_low
        // In native Ledger::handle_http (handle_fund_post):
        //   - CBOR decoding of Fund { nonce: u64, account: [u8; 32], amount: u64 } happens in read_envelope BEFORE handle_fund_post!
        //   - Inside handle_fund_post: SignerCount -> Key/WeakKey -> NotAdmin -> NonceTooLow!
        let account_res = parse_bytes32(&fund["account"]);
        let nonce_res = parse_i128(&fund["nonce"]).and_then(|n| Ok(u64::try_from(n)?));
        let amount_res = parse_i128(&fund["amount"]).and_then(|a| Ok(u64::try_from(a)?));

        let (account_case, nonce, amount) = match (account_res, nonce_res, amount_res) {
            (Ok(a), Ok(n), Ok(amt)) => (a, n, amt),
            _ => {
                // Out-of-width field (negative, > u64::MAX, or != 32 bytes):
                // Send malformed CBOR payload or report native envelope decode rejection!
                let mut enc = minicbor::Encoder::new(Vec::new());
                enc.array(2)?.str(crate::common::TEST_NETWORK)?;
                // Encode an invalid Fund payload (map/array with wrong field) through real handle_http
                enc.array(2)?.u8(0)?;
                enc.array(3)?;
                match parse_i128(&fund["nonce"]) {
                    Ok(n) if n >= 0 && n <= u64::MAX as i128 => {
                        enc.u64(n as u64)?;
                    }
                    Ok(n) => {
                        enc.i64(n.clamp(i64::MIN as i128, i64::MAX as i128) as i64)?;
                    }
                    Err(_) => {
                        enc.null()?;
                    }
                }
                let raw_acct = crate::common::parse_hex(&fund["account"]).unwrap_or_default();
                enc.bytes(&raw_acct)?;
                match parse_i128(&fund["amount"]) {
                    Ok(a) if a >= 0 && a <= u64::MAX as i128 => {
                        enc.u64(a as u64)?;
                    }
                    Ok(a) => {
                        enc.i64(a.clamp(i64::MIN as i128, i64::MAX as i128) as i64)?;
                    }
                    Err(_) => {
                        enc.null()?;
                    }
                }
                let payload = enc.into_writer();
                let env = if let [single] = signer_keys.as_slice() {
                    crate::common::build_sign1_envelope(single, payload)?
                } else {
                    crate::common::build_sign_envelope(&signer_keys, payload)?
                };
                let (st, _body) = post_cose(&ledger, env).await?;
                if st == StatusCode::BAD_REQUEST {
                    return Ok(rejected_answer(
                        "crate::funding::invalid_input",
                        "invalid-input",
                    ));
                }
                bail!("expected 400 Bad Request for malformed Fund, got {st}");
            }
        };

        let real_account = keybook.verifying_key(account_case).to_bytes();
        let env = encode_fund_envelope(
            &signer_keys,
            Fund {
                nonce,
                account: real_account,
                amount,
            },
        )?;
        let (status, body) = post_cose(&ledger, env).await?;
        if status == StatusCode::OK {
            tracked_keys.insert(account_case);
            let state = read_funding_state(&ledger, &keybook, &tracked_keys).await?;
            return Ok(final_answer(json!({
                "result": {"Credited": {"account": hex_json(&account_case)}},
                "accounts": state.accounts,
                "admin_nonce": state.admin_nonce,
                "blocks": state.blocks,
            })));
        }
        return Ok(classify_fund_error(status, &body));
    }

    if let Some(ga) = unwrap_variant(req, "GetAccount") {
        let acct_case = parse_bytes32(&ga["account"])?;
        let real_acct = keybook.verifying_key(acct_case).to_bytes();
        let mut client = wrpc_client(&ledger);
        let bal = account::get_balance(&mut client, &real_acct).await?;
        let nonce = account::get_nonce(&mut client, &real_acct).await?;
        match (nonce, bal) {
            (Ok(n), Ok(b)) => {
                let state = read_funding_state(&ledger, &keybook, &tracked_keys).await?;
                return Ok(final_answer(json!({
                    "result": {"AccountFound": {"account": {"Balance": {"nonce": u64_json(n), "balance": u64_json(b)}}}},
                    "accounts": state.accounts,
                    "admin_nonce": state.admin_nonce,
                    "blocks": state.blocks,
                })));
            }
            (Err(GetError::NotFound), _) | (_, Err(GetError::NotFound)) => {
                return Ok(rejected_answer(
                    "crate::funding::account_not_found",
                    "account-not-found",
                ));
            }
            (a, b) => bail!("unexpected GetAccount result: nonce={a:?}, balance={b:?}"),
        }
    }

    if req.as_str() == Some("GetHeight") {
        let mut client = wrpc_client(&ledger);
        let height = block::get_height(&mut client).await?;
        let state = read_funding_state(&ledger, &keybook, &tracked_keys).await?;
        return Ok(final_answer(json!({
            "result": {"Height": {"height": u64_json(height)}},
            "accounts": state.accounts,
            "admin_nonce": state.admin_nonce,
            "blocks": state.blocks,
        })));
    }

    if let Some(gb) = unwrap_variant(req, "GetBlock") {
        let h = parse_i128(&gb["height"])?;
        let Ok(height) = u64::try_from(h) else {
            return Ok(rejected_answer(
                "crate::funding::block_not_found",
                "block-not-found",
            ));
        };
        let mut client = wrpc_client(&ledger);
        let blk = block::get_block(&mut client, height).await?;
        match blk {
            None => {
                return Ok(rejected_answer(
                    "crate::funding::block_not_found",
                    "block-not-found",
                ));
            }
            Some(envelopes) => {
                let raw = envelopes
                    .first()
                    .ok_or_else(|| anyhow!("block {height} has no actions"))?;
                let action = decode_block_action(raw, &keybook)?;
                let state = read_funding_state(&ledger, &keybook, &tracked_keys).await?;
                return Ok(final_answer(json!({
                    "result": {"BlockFound": {"action": action}},
                    "accounts": state.accounts,
                    "admin_nonce": state.admin_nonce,
                    "blocks": state.blocks,
                })));
            }
        }
    }

    bail!("unexpected FundingRequest: {req}")
}

fn classify_fund_error(status: StatusCode, body: &str) -> Value {
    match status {
        StatusCode::BAD_REQUEST if body.starts_with("expected exactly one signer") => {
            rejected_answer(
                "crate::funding::invalid_signer_count",
                "invalid-signer-count",
            )
        }
        StatusCode::BAD_REQUEST => {
            rejected_answer("crate::funding::invalid_input", "invalid-input")
        }
        StatusCode::FORBIDDEN => rejected_answer("crate::funding::not_admin", "not-admin"),
        StatusCode::CONFLICT => rejected_answer("crate::funding::nonce_too_low", "nonce-too-low"),
        _ => could_not_apply(format!("unexpected native Fund error ({status}): {body}")),
    }
}

struct FundingState {
    accounts: Value,
    admin_nonce: Value,
    blocks: Value,
}

async fn read_funding_state(
    ledger: &Arc<Ledger>,
    keybook: &KeyBook,
    tracked_keys: &BTreeSet<[u8; 32]>,
) -> anyhow::Result<FundingState> {
    let mut client = wrpc_client(ledger);
    let admin_nonce = admin::get_nonce(&mut client).await?;
    let mut accounts = Vec::new();
    for &case_key in tracked_keys {
        // Look up mapped key
        let mut kb_lookup = KeyBook::new();
        let real_key = kb_lookup.verifying_key(case_key).to_bytes();
        let bal = account::get_balance(&mut client, &real_key).await?;
        let nonce = account::get_nonce(&mut client, &real_key).await?;
        if let (Ok(n), Ok(b)) = (nonce, bal) {
            accounts.push(json!([
                hex_json(&case_key),
                {"Balance": {"nonce": u64_json(n), "balance": u64_json(b)}}
            ]));
        }
    }
    let height = block::get_height(&mut client).await?;
    let mut blocks = Vec::with_capacity(height as usize);
    for h in 1..=height {
        if let Some(envs) = block::get_block(&mut client, h).await? {
            for env in envs {
                blocks.push(decode_block_action(&env, keybook)?);
            }
        }
    }
    Ok(FundingState {
        accounts: Value::Array(accounts),
        admin_nonce: u64_json(admin_nonce),
        blocks: Value::Array(blocks),
    })
}

fn decode_block_action(raw: &[u8], keybook: &KeyBook) -> anyhow::Result<Value> {
    let (_, env) = read_envelope(raw).context("failed to decode block action envelope")?;
    Ok(match env.message {
        Message::Fund(f) => json!({"Funded": {
            "account": hex_json(&keybook.unmap(&f.account)),
            "nonce": u64_json(f.nonce),
            "amount": u64_json(f.amount),
        }}),
        Message::Publish(p) => {
            let digest: [u8; 32] = Sha256::digest(&p.wasm).into();
            json!({"Published": {"digest": hex_json(&digest)}})
        }
        Message::Transaction(tx) => {
            let digest = tx.digest()?;
            json!({"Submitted": {"digest": hex_json(&digest)}})
        }
    })
}

/// Append a Wasm custom section to `wasm` so that `encode_publish_envelope` has
/// exact byte length `want_len`.
pub fn pad_component_to_envelope_len(
    key: &ed25519_dalek::SigningKey,
    nonce: u64,
    base_wasm: Vec<u8>,
    want_len: usize,
) -> anyhow::Result<Vec<u8>> {
    let base_len = encode_publish_envelope(
        key,
        Publish {
            nonce,
            wasm: base_wasm.clone().into_boxed_slice(),
        },
    )?
    .len();
    if base_len >= want_len {
        return Ok(base_wasm);
    }
    // Binary search on custom section payload length to hit exact COSE envelope size.
    let mut lo = 0usize;
    let mut hi = want_len - base_len + 32;
    while lo <= hi {
        let mid = (lo + hi) / 2;
        let candidate = append_custom_section(&base_wasm, mid);
        let len = encode_publish_envelope(
            key,
            Publish {
                nonce,
                wasm: candidate.clone().into_boxed_slice(),
            },
        )?
        .len();
        if len == want_len {
            return Ok(candidate);
        } else if len < want_len {
            lo = mid + 1;
        } else if mid == 0 {
            break;
        } else {
            hi = mid - 1;
        }
    }
    Ok(base_wasm)
}

fn append_custom_section(base_wasm: &[u8], payload_len: usize) -> Vec<u8> {
    let mut out = base_wasm.to_vec();
    let name = b"pad";
    let mut section_body = Vec::with_capacity(1 + name.len() + payload_len);
    section_body.push(name.len() as u8);
    section_body.extend_from_slice(name);
    section_body.resize(section_body.len() + payload_len, 0);
    out.push(0x00); // custom section id
    encode_uleb128(section_body.len(), &mut out);
    out.extend_from_slice(&section_body);
    out
}

fn encode_uleb128(mut val: usize, out: &mut Vec<u8>) {
    loop {
        let mut byte = (val & 0x7f) as u8;
        val >>= 7;
        if val != 0 {
            byte |= 0x80;
        }
        out.push(byte);
        if val == 0 {
            break;
        }
    }
}
