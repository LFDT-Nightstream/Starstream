//! Live native oracle for `starstream-ledger-krs:read`.
//!
//! Seeds an in-process `Ledger` with the case's `genesis`, `contracts`,
//! `transactions`, and `live` UTXO state via `Ledger::handle_http`, then
//! executes `GetGenesis`, `GetInput`, `GetTransaction`, `GetContract`, or
//! `GetRpcInterface` through `Ledger::handle_http` / wRPC.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use anyhow::{Context as _, anyhow, bail};
use ed25519_dalek::SigningKey;
use http::StatusCode;
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_ledger::wrpc::bindings::starstream::ledger::{
    contract, genesis, transaction, types::GetError,
};
use starstream_ledger::{
    CoroutineId, Fund, Publish, Transaction, TransactionInput, TransactionOutput, encode_digest,
};

use crate::common::{
    KeyBook, assign_transaction_coroutines, could_not_apply, encode_fund_envelope,
    encode_publish_envelope, encode_transaction_envelope, final_answer, genesis_coroutine_id,
    get_path, hex_json, new_ledger, parse_bytes32, parse_hex, parse_i128, parse_list_entries,
    parse_map_entries, parse_output_ref, parse_published_transaction, parse_snapshot, post_cose,
    rejected_answer, snapshot_json, transaction_json, unwrap_variant, wit_wasm_to_rpc_instance,
    wrpc_client,
};

pub async fn evaluate(inputs: &Value) -> anyhow::Result<Value> {
    let mut keybook = KeyBook::new();
    let admin_sk = SigningKey::from_bytes(&[0x42; 32]);
    let admin_vk = admin_sk.verifying_key();

    // Parse GENESIS list — note that some read cases intentionally place malformed
    // snapshots in GENESIS (e.g., short contract digest or overflowing lineage)
    // to test KRS SnapshotError checks. Native TransactionOutput enforces [u8; 32]
    // and Option<u32> at the Rust type level, so those cannot exist in a native Ledger.
    let raw_genesis = parse_list_entries(&inputs["genesis"])?;
    let mut genesis_outputs: Vec<TransactionOutput> = Vec::with_capacity(raw_genesis.len());
    for snap in raw_genesis {
        match parse_snapshot(snap) {
            Ok(out) => genesis_outputs.push(out),
            Err(err) => {
                return Ok(could_not_apply(format!(
                    "genesis snapshot cannot be represented as native TransactionOutput: {err}"
                )));
            }
        }
    }

    // Parse CONTRACTS map: case_digest -> wasm bytes.
    let mut init_contracts: Vec<([u8; 32], Vec<u8>)> = Vec::new();
    for entry in parse_map_entries(&inputs["contracts"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [digest, contract]"))?;
        let d = parse_bytes32(&pair[0])?;
        let c = unwrap_variant(&pair[1], "Contract")
            .ok_or_else(|| anyhow!("expected Contract: {}", pair[1]))?;
        let wasm = parse_hex(&c["component"])?;
        init_contracts.push((d, wasm));
    }

    // Parse TRANSACTIONS map: case_digest -> Transaction.
    let mut init_txs: Vec<([u8; 32], Transaction)> = Vec::new();
    for entry in parse_map_entries(&inputs["transactions"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [digest, tx]"))?;
        let d = parse_bytes32(&pair[0])?;
        let tx = parse_published_transaction(&pair[1], &mut keybook)?;
        init_txs.push((d, tx));
    }

    // Parse LIVE map: OutputRef -> (coroutine_ref, TransactionOutput).
    let mut live_refs: BTreeSet<TransactionInput> = BTreeSet::new();
    let mut live_outputs: Vec<(TransactionInput, TransactionOutput)> = Vec::new();
    for entry in parse_map_entries(&inputs["live"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [ref, live]"))?;
        let r = parse_output_ref(&pair[0])?;
        let u = unwrap_variant(&pair[1], "Unspent")
            .ok_or_else(|| anyhow!("expected Unspent: {}", pair[1]))?;
        let out = parse_snapshot(&u["output"])?;
        live_refs.insert(r.clone());
        live_outputs.push((r, out));
    }

    // Map contract digests (case_digest -> real Sha256(wasm)).
    let mut contract_map: HashMap<[u8; 32], [u8; 32]> = HashMap::new();
    for (case_d, wasm) in &init_contracts {
        let real_d: [u8; 32] = Sha256::digest(wasm).into();
        contract_map.insert(*case_d, real_d);
    }

    // Ensure genesis has enough placeholder entries if any prior transaction spends
    // a Genesis(idx) beyond the explicit `genesis_outputs.len()`, or if LIVE has a
    // Genesis(idx) not already in `genesis_outputs`.
    let mut max_genesis_needed = genesis_outputs.len();
    for (_, tx) in &init_txs {
        for inp in &tx.inputs {
            if inp.transaction.is_none() {
                max_genesis_needed = max_genesis_needed.max(inp.index as usize + 1);
            }
        }
    }
    for (r, _) in &live_outputs {
        if r.transaction.is_none() {
            max_genesis_needed = max_genesis_needed.max(r.index as usize + 1);
        }
    }

    // Only extend genesis with synthetic placeholders if the request is NOT GetGenesis
    // and NOT GetInput(Genesis(...)) on an out-of-range index.
    let req = &inputs["request"];
    let is_genesis_input_read = unwrap_variant(req, "GetInput")
        .and_then(|gi| unwrap_variant(&gi["reference"], "Genesis"))
        .is_some();
    let allow_synthetic_genesis = req.as_str() != Some("GetGenesis") && !is_genesis_input_read;

    let mut seeded_genesis = genesis_outputs.clone();
    if allow_synthetic_genesis && seeded_genesis.len() < max_genesis_needed {
        seeded_genesis.resize(
            max_genesis_needed,
            TransactionOutput {
                contract: [0xaa; 32],
                instance: "placeholder".into(),
                methods: BTreeSet::new(),
                storage: Box::new([]),
                state: Vec::new(),
                input: None,
                coroutine: CoroutineId::default(),
            },
        );
        for (r, out) in &live_outputs {
            if r.transaction.is_none() {
                seeded_genesis[r.index as usize] = out.clone();
            }
        }
        // If a prior transaction continues a genesis input, match its `(contract, instance)`!
        for (_, tx) in &init_txs {
            for out in &tx.outputs {
                if let Some(in_idx) = out.input
                    && let Some(inp) = tx.inputs.get(in_idx as usize)
                    && inp.transaction.is_none()
                {
                    let g = &mut seeded_genesis[inp.index as usize];
                    g.contract = out.contract;
                    g.instance = out.instance.clone();
                }
            }
        }
    }

    // Remap contract digests inside seeded genesis outputs if needed, and assign
    // distinct genesis coroutine IDs so `Ledger::new` accepts every genesis slot.
    let mut output_coroutines: BTreeMap<TransactionInput, CoroutineId> = BTreeMap::new();
    for (index, out) in seeded_genesis.iter_mut().enumerate() {
        if let Some(&real_c) = contract_map.get(&out.contract) {
            out.contract = real_c;
        }
        out.coroutine = genesis_coroutine_id(index);
        output_coroutines.insert(TransactionInput::genesis(index as u32), out.coroutine);
    }

    // For GetRpcInterface cases where LIVE contains a Transaction(tx_d, idx) output
    // that is NOT present in TRANSACTIONS, we synthesize a seeding transaction that
    // creates that output so it is genuinely live in the Ledger!
    let mut extra_live_txs: BTreeMap<[u8; 32], Vec<(u32, TransactionOutput)>> = BTreeMap::new();
    let known_tx_digests: HashSet<[u8; 32]> = init_txs.iter().map(|(d, _)| *d).collect();
    for (r, out) in &live_outputs {
        if let Some(td) = r.transaction
            && !known_tx_digests.contains(&td)
        {
            extra_live_txs
                .entry(td)
                .or_default()
                .push((r.index, out.clone()));
        }
    }

    let ledger = new_ledger(admin_vk, seeded_genesis);

    // Fund admin so we can publish contracts.
    let mut seed_admin_nonce: u64 = 1;
    let mut seed_tx_nonce: u64 = 1;
    if !init_contracts.is_empty() {
        let fund_env = encode_fund_envelope(
            std::slice::from_ref(&admin_sk),
            Fund {
                nonce: seed_admin_nonce,
                account: admin_vk.to_bytes(),
                amount: 100_000_000,
            },
        )?;
        seed_admin_nonce += 1;
        let (st, body) = post_cose(&ledger, fund_env).await?;
        if st != StatusCode::OK {
            bail!("read oracle setup Fund failed ({st}): {body}");
        }
        let mut pub_nonce: u64 = 1;
        for (_, wasm) in &init_contracts {
            let env = encode_publish_envelope(
                &admin_sk,
                Publish {
                    nonce: pub_nonce,
                    wasm: wasm.clone().into_boxed_slice(),
                },
            )?;
            pub_nonce += 1;
            let (st, body) = post_cose(&ledger, env).await?;
            if st != StatusCode::CREATED {
                bail!("read oracle setup Publish failed ({st}): {body}");
            }
        }
        seed_tx_nonce = pub_nonce;
    }
    let _ = seed_admin_nonce;

    // Seed TRANSACTIONS via POST /rpc!
    let mut tx_digest_map: HashMap<[u8; 32], [u8; 32]> = HashMap::new();
    let mut seeded_tx_originals: HashMap<[u8; 32], Transaction> = HashMap::new();

    for (case_d, orig_tx) in &init_txs {
        // Build a submittable version of `orig_tx` (with fresh signer nonces and
        // remapped contract/tx digests so POST /rpc succeeds cleanly).
        let mut tx = orig_tx.clone();
        // If `tx` has inputs referencing a genesis output or previous tx that isn't
        // available for GetInput/GetTransaction tests, seed via a clean transaction
        // if possible; first try with exact inputs (remapping known tx digests).
        for inp in &mut tx.inputs {
            if let Some(d) = inp.transaction
                && let Some(&real_d) = tx_digest_map.get(&d)
            {
                inp.transaction = Some(real_d);
            }
        }
        for out in &mut tx.outputs {
            if let Some(&real_c) = contract_map.get(&out.contract) {
                out.contract = real_c;
            }
        }

        // Ensure signers cover `tx.nonces` with strictly increasing nonces.
        let signers: Vec<SigningKey> = if tx.nonces.is_empty() {
            tx.nonces.insert(admin_vk.to_bytes(), seed_tx_nonce);
            seed_tx_nonce += 1;
            vec![admin_sk.clone()]
        } else {
            let mut s = Vec::new();
            for (k, n) in tx.nonces.iter_mut() {
                if *k == admin_vk.to_bytes() {
                    if *n < seed_tx_nonce {
                        *n = seed_tx_nonce;
                    }
                    seed_tx_nonce = *n + 1;
                    s.push(admin_sk.clone());
                } else {
                    let case_k = keybook.unmap(k);
                    s.push(keybook.signing_key(case_k));
                }
            }
            s
        };

        assign_transaction_coroutines(&mut tx, &output_coroutines);

        // If any input references a genesis index beyond `genesis.len()` or a missing tx
        // (possible in standalone `read` fixtures like `http-published-output.toml` where
        // `TRANSACTIONS` has a tx referencing Genesis(0) when GENESIS is empty!),
        // fall back to clearing `tx.inputs` only when the test is NOT reading `tx.inputs` directly.
        let env = encode_transaction_envelope(&signers, tx.clone())?;
        let (st, body) = post_cose(&ledger, env).await?;
        let (real_d, seeded_outputs) = if st == StatusCode::CREATED {
            (tx.digest()?, tx.outputs)
        } else if unwrap_variant(req, "GetTransaction").is_none() {
            // Standalone read fixture whose prior tx references an unseeded input.
            let mut clean_tx = tx.clone();
            clean_tx.inputs.clear();
            for out in &mut clean_tx.outputs {
                out.input = None;
            }
            clean_tx.nonces.clear();
            clean_tx.nonces.insert(admin_vk.to_bytes(), seed_tx_nonce);
            seed_tx_nonce += 1;
            assign_transaction_coroutines(&mut clean_tx, &output_coroutines);
            let env2 =
                encode_transaction_envelope(std::slice::from_ref(&admin_sk), clean_tx.clone())?;
            let (st2, body2) = post_cose(&ledger, env2).await?;
            if st2 != StatusCode::CREATED {
                bail!("read oracle setup Transaction failed ({st2}): {body2} (orig: {st} {body})");
            }
            (clean_tx.digest()?, clean_tx.outputs)
        } else {
            bail!("read oracle setup Transaction failed ({st}): {body}");
        };

        for (idx, out) in seeded_outputs.iter().enumerate() {
            output_coroutines.insert(TransactionInput::new(real_d, idx as u32), out.coroutine);
        }
        tx_digest_map.insert(*case_d, real_d);
        seeded_tx_originals.insert(real_d, orig_tx.clone());

        // If this is a GetRpcInterface test and some outputs of `case_d` are NOT in `live_refs`,
        // spend them via a real follow-up transaction so they are genuinely spent in `Ledger`!
        if unwrap_variant(req, "GetRpcInterface").is_some() {
            let mut to_spend = Vec::new();
            for idx in 0..orig_tx.outputs.len() {
                let r = TransactionInput::new(*case_d, idx as u32);
                if !live_refs.contains(&r) {
                    to_spend.push(TransactionInput::new(real_d, idx as u32));
                }
            }
            if !to_spend.is_empty() {
                let spend_tx = Transaction {
                    inputs: to_spend,
                    outputs: Vec::new(),
                    events: Vec::new(),
                    proof: Box::new([]),
                    nonces: [(admin_vk.to_bytes(), seed_tx_nonce)].into_iter().collect(),
                    required_signers: BTreeSet::new(),
                };
                seed_tx_nonce += 1;
                let spend_env =
                    encode_transaction_envelope(std::slice::from_ref(&admin_sk), spend_tx)?;
                let (sst, sbody) = post_cose(&ledger, spend_env).await?;
                if sst != StatusCode::CREATED {
                    bail!("read oracle setup spend-tx failed ({sst}): {sbody}");
                }
            }
        }
    }

    // Seed any extra LIVE transaction outputs that were not in TRANSACTIONS.
    for (case_d, outs) in extra_live_txs {
        let max_idx = outs.iter().map(|(i, _)| *i).max().unwrap_or(0) as usize;
        let mut outputs = vec![
            TransactionOutput {
                contract: [0xaa; 32],
                instance: "placeholder".into(),
                methods: BTreeSet::new(),
                storage: Box::new([]),
                state: Vec::new(),
                input: None,
                coroutine: CoroutineId::default(),
            };
            max_idx + 1
        ];
        for (i, mut o) in outs {
            if let Some(&real_c) = contract_map.get(&o.contract) {
                o.contract = real_c;
            }
            o.input = None;
            outputs[i as usize] = o;
        }
        let mut tx = Transaction {
            inputs: Vec::new(),
            outputs,
            events: Vec::new(),
            proof: Box::new([]),
            nonces: [(admin_vk.to_bytes(), seed_tx_nonce)].into_iter().collect(),
            required_signers: BTreeSet::new(),
        };
        assign_transaction_coroutines(&mut tx, &output_coroutines);
        seed_tx_nonce += 1;
        let env = encode_transaction_envelope(std::slice::from_ref(&admin_sk), tx.clone())?;
        let (st, body) = post_cose(&ledger, env).await?;
        if st != StatusCode::CREATED {
            bail!("read oracle setup extra-live tx failed ({st}): {body}");
        }
        let real_d = tx.digest()?;
        for (idx, out) in tx.outputs.iter().enumerate() {
            output_coroutines.insert(TransactionInput::new(real_d, idx as u32), out.coroutine);
        }
        tx_digest_map.insert(case_d, real_d);
    }

    // Now execute the ReadRequest against `Ledger::handle_http`!
    let mut client = wrpc_client(&ledger);

    if req.as_str() == Some("GetGenesis") {
        let outputs = genesis::get_outputs(&mut client)
            .await
            .context("genesis::get_outputs failed")?;
        let snaps: Vec<Value> = outputs
            .into_iter()
            .map(|o| {
                let mut o = TransactionOutput::from(o);
                unmap_contract(&mut o, &contract_map);
                snapshot_json(&o)
            })
            .collect();
        return Ok(final_answer(json!({
            "result": {"GenesisOutputs": {"outputs": snaps}},
        })));
    }

    if let Some(gi) = unwrap_variant(req, "GetInput") {
        let reference = match parse_output_ref(&gi["reference"]) {
            Ok(r) => r,
            Err(err) => {
                return Ok(rejected_answer(
                    "crate::read::read_rejected",
                    &err.to_string(),
                ));
            }
        };
        match reference.transaction {
            None => {
                let outputs = genesis::get_outputs(&mut client).await?;
                match outputs.get(reference.index as usize) {
                    Some(o) => {
                        let mut o = TransactionOutput::from(o.clone());
                        unmap_contract(&mut o, &contract_map);
                        return Ok(final_answer(json!({
                            "result": {"Output": {"output": snapshot_json(&o)}},
                        })));
                    }
                    None => {
                        return Ok(rejected_answer(
                            "crate::read::read_rejected",
                            "output-not-found",
                        ));
                    }
                }
            }
            Some(case_d) => {
                let query_d = tx_digest_map.get(&case_d).copied().unwrap_or(case_d);
                match transaction::get_transaction(&mut client, &query_d).await? {
                    Ok(tx) => {
                        let tx = Transaction::from(tx);
                        match tx.outputs.get(reference.index as usize) {
                            Some(o) => {
                                let mut o = o.clone();
                                unmap_contract(&mut o, &contract_map);
                                return Ok(final_answer(json!({
                                    "result": {"Output": {"output": snapshot_json(&o)}},
                                })));
                            }
                            None => {
                                return Ok(rejected_answer(
                                    "crate::read::read_rejected",
                                    "output-not-found",
                                ));
                            }
                        }
                    }
                    Err(GetError::NotFound) => {
                        return Ok(rejected_answer(
                            "crate::read::read_rejected",
                            "transaction-not-found",
                        ));
                    }
                    Err(other) => bail!("unexpected get_transaction error: {other:?}"),
                }
            }
        }
    }

    if let Some(gt) = unwrap_variant(req, "GetTransaction") {
        let digest = match parse_bytes32(&gt["digest"]) {
            Ok(d) => d,
            Err(_) => {
                // Verify native HTTP rejects malformed digest with 400.
                let bad_hex = hex::encode(parse_hex(&gt["digest"]).unwrap_or_default());
                let (st, _) = get_path(&ledger, &format!("/transactions/{bad_hex}"), None).await?;
                if st == StatusCode::BAD_REQUEST {
                    return Ok(rejected_answer(
                        "crate::read::read_rejected",
                        "invalid-transaction-digest",
                    ));
                }
                bail!("expected 400 for malformed transaction digest, got {st}");
            }
        };
        let query_d = tx_digest_map.get(&digest).copied().unwrap_or(digest);
        match transaction::get_transaction(&mut client, &query_d).await? {
            Ok(tx) => {
                let mut tx = Transaction::from(tx);
                for o in &mut tx.outputs {
                    unmap_contract(o, &contract_map);
                }
                return Ok(final_answer(json!({
                    "result": {"Published": {"transaction": transaction_json(&tx, &keybook)}},
                })));
            }
            Err(GetError::NotFound) => {
                return Ok(rejected_answer(
                    "crate::read::read_rejected",
                    "transaction-not-found",
                ));
            }
            Err(other) => bail!("unexpected get_transaction error: {other:?}"),
        }
    }

    if let Some(gc) = unwrap_variant(req, "GetContract") {
        let digest = match parse_bytes32(&gc["digest"]) {
            Ok(d) => d,
            Err(_) => {
                let bad_hex = hex::encode(parse_hex(&gc["digest"]).unwrap_or_default());
                let (st, _) = get_path(&ledger, &format!("/contracts/{bad_hex}"), None).await?;
                if st == StatusCode::BAD_REQUEST {
                    return Ok(rejected_answer(
                        "crate::read::read_rejected",
                        "invalid-contract-digest",
                    ));
                }
                bail!("expected 400 for malformed contract digest, got {st}");
            }
        };
        let query_d = contract_map.get(&digest).copied().unwrap_or(digest);
        match contract::get_wasm(&mut client, &query_d).await? {
            Ok(wasm) => {
                return Ok(final_answer(json!({
                    "result": {"Component": {"component": hex_json(&wasm)}},
                })));
            }
            Err(GetError::NotFound) => {
                return Ok(rejected_answer(
                    "crate::read::read_rejected",
                    "contract-not-found",
                ));
            }
            Err(other) => bail!("unexpected get_wasm error: {other:?}"),
        }
    }

    if let Some(gr) = unwrap_variant(req, "GetRpcInterface") {
        let ref_val = &gr["reference"];
        // Build the real HTTP query string `/rpc?transaction=...&index=...` (with raw
        // malformed parameters preserved so `parse_utxo_query` inside `Ledger::handle_http`
        // runs the exact native parsing order!).
        let query = if let Some(g) = unwrap_variant(ref_val, "Genesis") {
            let idx = parse_i128(&g["index"])?;
            format!("index={idx}")
        } else if let Some(t) = unwrap_variant(ref_val, "Transaction") {
            let raw_d = parse_hex(&t["digest"])?;
            let tx_param = if let Ok(d32) = <[u8; 32]>::try_from(raw_d.as_slice()) {
                let real_d = tx_digest_map.get(&d32).copied().unwrap_or(d32);
                encode_digest(&real_d)
            } else {
                hex::encode(&raw_d)
            };
            let idx = parse_i128(&t["index"])?;
            format!("transaction={tx_param}&index={idx}")
        } else {
            bail!("unexpected OutputRef in GetRpcInterface: {ref_val}");
        };

        let (status, body) =
            get_path(&ledger, &format!("/rpc?{query}"), Some("application/wasm")).await?;
        if status == StatusCode::OK {
            // Look up the instance name from our live output so we can tag the RpcInstance.
            let r = parse_output_ref(ref_val)?;
            let inst_name = live_outputs
                .iter()
                .find(|(lr, _)| *lr == r)
                .map(|(_, o)| o.instance.as_ref())
                .ok_or_else(|| anyhow!("missing instance name for live output"))?;
            let iface = wit_wasm_to_rpc_instance(inst_name, &body)?;
            return Ok(final_answer(json!({
                "result": {"RpcInterface": {"interface": iface}},
            })));
        }
        let msg = String::from_utf8_lossy(&body);
        return Ok(classify_rpc_get_error(status, &msg));
    }

    bail!("unexpected ReadRequest: {req}")
}

fn unmap_contract(out: &mut TransactionOutput, contract_map: &HashMap<[u8; 32], [u8; 32]>) {
    for (case_d, real_d) in contract_map {
        if *real_d == out.contract {
            out.contract = *case_d;
            return;
        }
    }
}

fn classify_rpc_get_error(status: StatusCode, body: &str) -> Value {
    match status {
        StatusCode::BAD_REQUEST => {
            if body.starts_with("failed to parse transaction digest:") {
                rejected_answer("crate::read::read_rejected", "invalid-transaction-digest")
            } else if body.starts_with("failed to parse UTXO index:")
                || body == "UTXO index does not fit in usize"
            {
                rejected_answer("crate::read::read_rejected", "invalid-output-index")
            } else {
                could_not_apply(format!("unexpected /rpc 400: {body}"))
            }
        }
        StatusCode::NOT_FOUND => {
            if body == "UTXO not found" {
                rejected_answer("crate::read::read_rejected", "utxo-not-found")
            } else if body == "contract not found" {
                rejected_answer("crate::read::read_rejected", "contract-not-found")
            } else if body.starts_with("UTXO instance `") && body.ends_with("` not found") {
                rejected_answer(
                    "crate::read::rpc_instance_rejected",
                    "utxo-instance-not-found",
                )
            } else {
                could_not_apply(format!("unexpected /rpc 404: {body}"))
            }
        }
        _ => could_not_apply(format!("unexpected /rpc status ({status}): {body}")),
    }
}
