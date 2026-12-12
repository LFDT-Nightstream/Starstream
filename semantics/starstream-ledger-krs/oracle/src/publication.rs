//! Live native oracle for `starstream-ledger-krs:publication`.
//!
//! Seeds a live `Ledger` with the case's initial `accounts`, `contracts`, and
//! `blocks`, then executes `Publish` through `Ledger::handle_http` and reads
//! back `contracts`, `accounts`, and `blocks` via HTTP / wRPC.

use std::collections::BTreeSet;
use std::sync::Arc;

use anyhow::{Context as _, anyhow, bail};
use http::StatusCode;
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_ledger::cose::read_envelope;
use starstream_ledger::server::Ledger;
use starstream_ledger::wrpc::bindings::starstream::ledger::{account, block, contract};
use starstream_ledger::{Fund, Message, Publish, TransactionOutput};

use crate::common::{
    KeyBook, could_not_apply, encode_fund_envelope, encode_publish_envelope, final_answer,
    genesis_coroutine_id, get_path, hex_json, new_ledger, parse_bytes32, parse_hex, parse_i128,
    parse_list_entries, parse_map_entries, post_cose, rejected_answer, u64_json, unwrap_variant,
    wit_wasm_to_rpc_instance, wrpc_client,
};

/// Discover all top-level UTXO instance exports in component order independently
/// of the expected policy result. The server still derives their RPC methods.
fn instance_names(wasm: &[u8]) -> anyhow::Result<Vec<String>> {
    use wasmparser::component_types::{ComponentAnyTypeId, ComponentEntityType};
    use wasmparser::{ComponentExternalKind, Parser, Payload, Validator, WasmFeatures};
    let types = Validator::new_with_features(WasmFeatures::default() | WasmFeatures::CM_IMPLEMENTS)
        .validate_all(wasm)?;
    let mut names = Vec::new();
    let mut depth = 0_usize;
    for payload in Parser::new(0).parse_all(wasm) {
        match payload? {
            Payload::ModuleSection { .. } | Payload::ComponentSection { .. } => depth += 1,
            Payload::End(_) => depth = depth.saturating_sub(1),
            Payload::ComponentExportSection(exports) if depth == 0 => {
                for export in exports {
                    let export = export?;
                    if export.kind != ComponentExternalKind::Instance {
                        continue;
                    }
                    let name = export.name.name;
                    let item = types
                        .component_item_for_export(name)
                        .context("missing instance export")?;
                    if let ComponentEntityType::Instance(id) = item.ty
                        && let Some(utxo) = types[id].exports.get("utxo")
                        && matches!(
                            utxo.ty,
                            ComponentEntityType::Type {
                                created: ComponentAnyTypeId::Resource(_),
                                ..
                            }
                        )
                    {
                        names.push(name.to_owned());
                    }
                }
            }
            _ => {}
        }
    }
    Ok(names)
}

pub async fn evaluate(inputs: &Value) -> anyhow::Result<Value> {
    let mut keybook = KeyBook::new();
    let publisher_case = parse_bytes32(&inputs["publisher"])?;
    let publisher_sk = keybook.signing_key(publisher_case);
    let publisher_vk = publisher_sk.verifying_key();

    let pub_req = unwrap_variant(&inputs["request"], "Publish")
        .ok_or_else(|| anyhow!("expected Publish request: {}", inputs["request"]))?;

    // Check input validity that native Publish cannot represent directly:
    // - `digest` must be 32 bytes (and match Sha256(component))
    // - `nonce` and `fee` must fit in u64
    // - `rpc` must not be `Pending` (an internal KRS handoff sentinel)
    let digest_res = parse_bytes32(&pub_req["digest"]);
    let nonce_res = parse_i128(&pub_req["nonce"]).and_then(|n| Ok(u64::try_from(n)?));
    let fee_res = parse_i128(&pub_req["fee"]).and_then(|f| Ok(u64::try_from(f)?));
    let rpc_is_pending = pub_req["rpc"].as_str() == Some("Pending");
    let wasm = parse_hex(&pub_req["component"])?;

    if digest_res.is_err() || nonce_res.is_err() || fee_res.is_err() || rpc_is_pending {
        // Note: in KRS publication.rs, malformed_publication_input and pending_policy_input
        // return InvalidInput even if the Wasm component has an unsupported RPC method.
        // Native Ledger::handle_http validates COSE/CBOR decoding (nonce: u64) BEFORE Wasm/WIT,
        // whereas digest and fee are computed by the server from `wasm` and `envelope.len()`.
        // If `nonce` is out of u64 range, sending malformed CBOR genuinely fails at COSE/CBOR decode -> 400!
        // If `digest` is short, `fee` is out of u64, or `rpc == Pending`, those are KRS boundary-level
        // malformed inputs that cannot be constructed as a native Publish request.
        if nonce_res.is_err() {
            let ledger = new_ledger(publisher_vk, Vec::new());
            let replacement = crate::common::integer_field(parse_i128(&pub_req["nonce"])?)?;
            crate::common::check_invalid_field(
                &ledger,
                &[publisher_sk],
                Message::Publish(Publish {
                    nonce: 1,
                    wasm: wasm.into_boxed_slice(),
                }),
                0,
                replacement,
            )
            .await?;
            return Ok(rejected_answer(
                "crate::publication::invalid_input",
                "invalid-input",
            ));
        }
        return Ok(could_not_apply(
            "KRS publication input has a synthetic malformed digest, out-of-u64 fee, or Pending policy sentinel not constructible as a native Publish COSE envelope",
        ));
    }

    let req_digest = digest_res?;
    let req_nonce = nonce_res?;
    let req_fee = fee_res?;

    // Verify that the real SHA-256 of the embedded Wasm component matches `req_digest`.
    let actual_digest: [u8; 32] = Sha256::digest(&wasm).into();
    if actual_digest != req_digest {
        return Ok(could_not_apply(format!(
            "case digest {} != Sha256(component) {}",
            hex::encode(req_digest),
            hex::encode(actual_digest)
        )));
    }

    // Also check that the actual COSE_Sign1 envelope length matches `req_fee`.
    let publish_env = encode_publish_envelope(
        &publisher_sk,
        Publish {
            nonce: req_nonce,
            wasm: wasm.clone().into_boxed_slice(),
        },
    )?;
    if publish_env.len() as u64 != req_fee {
        return Ok(could_not_apply(format!(
            "native COSE envelope length {} != case fee {req_fee}",
            publish_env.len()
        )));
    }

    // Parse initial contracts, accounts, and blocks.
    let mut init_contracts: Vec<([u8; 32], Vec<u8>, Vec<String>)> = Vec::new();
    for entry in parse_map_entries(&inputs["contracts"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [digest, contract]"))?;
        let d = parse_bytes32(&pair[0])?;
        let c = unwrap_variant(&pair[1], "Contract")
            .ok_or_else(|| anyhow!("expected Contract: {}", pair[1]))?;
        let bytes = parse_hex(&c["component"])?;
        let names = instance_names(&bytes)?;
        init_contracts.push((d, bytes, names));
    }

    let mut init_accounts: Vec<([u8; 32], u64, u64)> = Vec::new();
    for entry in parse_map_entries(&inputs["accounts"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [key, account]"))?;
        let k = parse_bytes32(&pair[0])?;
        let b = unwrap_variant(&pair[1], "Balance")
            .ok_or_else(|| anyhow!("expected Balance: {}", pair[1]))?;
        let nonce = u64::try_from(parse_i128(&b["nonce"])?)?;
        let balance = u64::try_from(parse_i128(&b["balance"])?)?;
        init_accounts.push((k, nonce, balance));
    }

    let init_blocks = parse_list_entries(&inputs["blocks"])?;

    // Collect every UTXO instance name we want to read back via GET /rpc?index=i
    // after publication succeeds.
    let mut rpc_targets: Vec<([u8; 32], String)> = Vec::new();
    for (d, _, names) in &init_contracts {
        for n in names {
            rpc_targets.push((*d, n.clone()));
        }
    }
    let req_instance_names = instance_names(&wasm)?;
    rpc_targets.extend(req_instance_names.iter().map(|n| (req_digest, n.clone())));

    let genesis: Vec<TransactionOutput> = rpc_targets
        .iter()
        .enumerate()
        .map(|(index, (contract_digest, inst_name))| TransactionOutput {
            contract: *contract_digest,
            instance: inst_name.clone().into_boxed_str(),
            methods: BTreeSet::new(),
            storage: Box::new([]),
            state: Vec::new(),
            input: None,
            coroutine: genesis_coroutine_id(index),
        })
        .collect();

    // Use a separate admin key if publisher is unfunded, or publisher as admin if funded!
    let ledger_admin_sk = publisher_sk.clone();
    let ledger = new_ledger(ledger_admin_sk.verifying_key(), genesis);

    // Seed initial blocks (Funded / Published) in order, plus any extra account nonces.
    let mut tracked_accounts: BTreeSet<[u8; 32]> =
        init_accounts.iter().map(|(k, _, _)| *k).collect();
    let mut tracked_contracts: Vec<([u8; 32], Vec<String>)> = Vec::new();
    let mut seed_admin_nonce: u64 = 0;
    let mut seeded_pub_nonces: std::collections::HashMap<[u8; 32], u64> =
        std::collections::HashMap::new();

    // Replay initial blocks faithfully so `blocks` matches 1-for-1!
    for blk in init_blocks {
        if let Some(f) = unwrap_variant(blk, "Funded") {
            let acct = parse_bytes32(&f["account"])?;
            let nonce = u64::try_from(parse_i128(&f["nonce"])?)?;
            let amount = u64::try_from(parse_i128(&f["amount"])?)?;
            tracked_accounts.insert(acct);
            seed_admin_nonce = nonce;
            let real_acct = keybook.verifying_key(acct).to_bytes();
            let env = encode_fund_envelope(
                std::slice::from_ref(&ledger_admin_sk),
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
        } else if let Some(p) = unwrap_variant(blk, "Published") {
            let d = parse_bytes32(&p["digest"])?;
            let (_, c_wasm, c_names) = init_contracts
                .iter()
                .find(|(cd, _, _)| *cd == d)
                .ok_or_else(|| anyhow!("Published block digest not in CONTRACTS"))?;
            let prev_n = seeded_pub_nonces.entry(publisher_case).or_insert(0);
            *prev_n += 1;
            let env = encode_publish_envelope(
                &publisher_sk,
                Publish {
                    nonce: *prev_n,
                    wasm: c_wasm.clone().into_boxed_slice(),
                },
            )?;
            let (st, body) = post_cose(&ledger, env).await?;
            if st != StatusCode::CREATED {
                bail!("seeding Published block failed ({st}): {body}");
            }
            tracked_contracts.push((d, c_names.clone()));
        }
    }

    // Seed any pre-existing contracts that weren't in `init_blocks`.
    for (d, c_wasm, c_names) in &init_contracts {
        if tracked_contracts.iter().any(|(td, _)| td == d) {
            continue;
        }
        // Use a temporary funded publisher key so we don't disturb `publisher`'s nonce/balance!
        let tmp_sk = ed25519_dalek::SigningKey::from_bytes(&[0x99; 32]);
        seed_admin_nonce += 1;
        let fund_env = encode_fund_envelope(
            std::slice::from_ref(&ledger_admin_sk),
            Fund {
                nonce: seed_admin_nonce,
                account: tmp_sk.verifying_key().to_bytes(),
                amount: 1_048_576,
            },
        )?;
        let (st, body) = post_cose(&ledger, fund_env).await?;
        if st != StatusCode::OK {
            bail!("seeding temp publisher fund failed ({st}): {body}");
        }
        let pub_env = encode_publish_envelope(
            &tmp_sk,
            Publish {
                nonce: 1,
                wasm: c_wasm.clone().into_boxed_slice(),
            },
        )?;
        let (st, body) = post_cose(&ledger, pub_env).await?;
        if st != StatusCode::CREATED {
            bail!("seeding pre-existing contract failed ({st}): {body}");
        }
        tracked_contracts.push((*d, c_names.clone()));
    }

    // Seed any account in `init_accounts` whose balance or nonce wasn't already set by `init_blocks`.
    let mut client = wrpc_client(&ledger);
    for (acct, target_nonce, target_bal) in &init_accounts {
        let sk = keybook.signing_key(*acct);
        let real_pk = sk.verifying_key().to_bytes();
        let cur_bal = account::get_balance(&mut client, &real_pk).await?;
        let cur_nonce = account::get_nonce(&mut client, &real_pk).await?;
        match cur_bal {
            Err(_) => {
                seed_admin_nonce += 1;
                let fund_env = encode_fund_envelope(
                    std::slice::from_ref(&ledger_admin_sk),
                    Fund {
                        nonce: seed_admin_nonce,
                        account: real_pk,
                        amount: *target_bal,
                    },
                )?;
                let (st, body) = post_cose(&ledger, fund_env).await?;
                if st != StatusCode::OK {
                    bail!("seeding account balance failed ({st}): {body}");
                }
            }
            Ok(b) if b < *target_bal => {
                seed_admin_nonce += 1;
                let fund_env = encode_fund_envelope(
                    std::slice::from_ref(&ledger_admin_sk),
                    Fund {
                        nonce: seed_admin_nonce,
                        account: real_pk,
                        amount: *target_bal - b,
                    },
                )?;
                let (st, body) = post_cose(&ledger, fund_env).await?;
                if st != StatusCode::OK {
                    bail!("topping up account balance failed ({st}): {body}");
                }
            }
            Ok(b) if b > *target_bal => {
                bail!("seeded balance {b} exceeds target balance {target_bal}");
            }
            Ok(_) => {}
        }
        let cur_n = cur_nonce.unwrap_or(0);
        if cur_n < *target_nonce {
            // Advance account.last_nonce without pushing a block or changing balance,
            // using the native ledger's insufficient-balance Publish refusal (402).
            let base_wasm = wasm_encoder::Component::new().finish();
            let Some(want_len) = crate::funding::refusal_envelope_len(*target_bal) else {
                return Ok(could_not_apply(
                    "balance precludes insufficient-funds nonce setup",
                ));
            };
            let padded = crate::funding::pad_component_to_envelope_len(
                &sk,
                *target_nonce,
                base_wasm,
                want_len,
            )?;
            let env = encode_publish_envelope(
                &sk,
                Publish {
                    nonce: *target_nonce,
                    wasm: padded.into_boxed_slice(),
                },
            )?;
            let (st, body) = post_cose(&ledger, env).await?;
            if st != StatusCode::PAYMENT_REQUIRED {
                bail!("seeding account nonce via 402 Publish failed ({st}): {body}");
            }
        }
    }

    // Execute the target Publish COSE envelope!
    let (status, body) = post_cose(&ledger, publish_env).await?;
    if status == StatusCode::CREATED {
        tracked_contracts.push((req_digest, req_instance_names));
        let state = read_publication_state(
            &ledger,
            &keybook,
            &tracked_accounts,
            &tracked_contracts,
            &rpc_targets,
        )
        .await?;
        return Ok(final_answer(json!({
            "result": {"Stored": {"digest": hex_json(&req_digest)}},
            "contracts": state.contracts,
            "accounts": state.accounts,
            "blocks": state.blocks,
        })));
    }

    Ok(classify_publish_error(status, &body))
}

fn classify_publish_error(status: StatusCode, body: &str) -> Value {
    match status {
        StatusCode::BAD_REQUEST => {
            if let Some(msg) = body.strip_prefix("failed to build contract WIT: ") {
                if msg.ends_with(" is asynchronous") {
                    return rejected_answer(
                        "crate::publication::rpc_asynchronous",
                        "rpc-asynchronous",
                    );
                }
                if msg.ends_with(" has an unsupported type") {
                    return rejected_answer(
                        "crate::publication::rpc_unsupported_parameter",
                        "rpc-unsupported-parameter",
                    );
                }
                if msg.ends_with(" has an unsupported result type") {
                    return rejected_answer(
                        "crate::publication::rpc_unsupported_result",
                        "rpc-unsupported-result",
                    );
                }
            }
            could_not_apply(format!("native Publish 400 outside modeled policy: {body}"))
        }
        StatusCode::CONFLICT => {
            if body.starts_with("contract `") && body.ends_with("` already exists") {
                rejected_answer("crate::publication::duplicate", "already-exists")
            } else if body.starts_with("nonce must be higher than ") {
                rejected_answer("crate::publication::nonce_too_low", "nonce-too-low")
            } else {
                could_not_apply(format!("unexpected Publish 409: {body}"))
            }
        }
        StatusCode::PAYMENT_REQUIRED => {
            if body.starts_with("account ID `") && body.ends_with("` not found") {
                rejected_answer("crate::publication::account_not_found", "account-not-found")
            } else if body.starts_with("balance insufficient, ") {
                rejected_answer(
                    "crate::publication::insufficient_balance",
                    "insufficient-balance",
                )
            } else {
                could_not_apply(format!("unexpected Publish 402: {body}"))
            }
        }
        _ => could_not_apply(format!("unexpected Publish status ({status}): {body}")),
    }
}

struct PublicationState {
    contracts: Value,
    accounts: Value,
    blocks: Value,
}

async fn read_publication_state(
    ledger: &Arc<Ledger>,
    keybook: &KeyBook,
    tracked_accounts: &BTreeSet<[u8; 32]>,
    tracked_contracts: &[([u8; 32], Vec<String>)],
    rpc_targets: &[([u8; 32], String)],
) -> anyhow::Result<PublicationState> {
    let mut client = wrpc_client(ledger);

    let mut contracts = Vec::new();
    for (digest, names) in tracked_contracts {
        let wasm = contract::get_wasm(&mut client, digest)
            .await?
            .map_err(|e| anyhow!("get_wasm failed: {e:?}"))?;
        let mut interfaces = Vec::new();
        for name in names {
            let idx = rpc_targets
                .iter()
                .position(|(d, n)| d == digest && n == name)
                .ok_or_else(|| anyhow!("missing genesis index for {name}"))?;
            let (st, wit_wasm) = get_path(
                ledger,
                &format!("/rpc?index={idx}"),
                Some("application/wasm"),
            )
            .await?;
            if st != StatusCode::OK {
                bail!("GET /rpc?index={idx} failed ({st})");
            }
            interfaces.push(wit_wasm_to_rpc_instance(name, &wit_wasm)?);
        }
        contracts.push(json!([
            hex_json(digest),
            {"Contract": {
                "component": hex_json(&wasm),
                "interfaces": interfaces,
            }}
        ]));
    }

    let mut accounts = Vec::new();
    for &case_key in tracked_accounts {
        let mut kb = KeyBook::new();
        let real_key = kb.verifying_key(case_key).to_bytes();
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
    let mut blocks = Vec::new();
    for h in 1..=height {
        if let Some(envs) = block::get_block(&mut client, h).await? {
            for raw in envs {
                let (_, env) = read_envelope(&raw).context("decode block envelope")?;
                match env.message {
                    Message::Fund(f) => blocks.push(json!({"Funded": {
                        "account": hex_json(&keybook.unmap(&f.account)),
                        "nonce": u64_json(f.nonce),
                        "amount": u64_json(f.amount),
                    }})),
                    Message::Publish(p) => {
                        let d: [u8; 32] = Sha256::digest(&p.wasm).into();
                        blocks.push(json!({"Published": {"digest": hex_json(&d)}}));
                    }
                    Message::Transaction(tx) => {
                        let d = tx.digest()?;
                        blocks.push(json!({"Submitted": {"digest": hex_json(&d)}}));
                    }
                }
            }
        }
    }

    Ok(PublicationState {
        contracts: Value::Array(contracts),
        accounts: Value::Array(accounts),
        blocks: Value::Array(blocks),
    })
}
