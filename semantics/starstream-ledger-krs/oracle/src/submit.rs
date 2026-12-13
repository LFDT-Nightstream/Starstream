//! Live native oracle for `starstream-ledger-krs:submit`.
//!
//! Seeds an in-process `Ledger` with the case's `admin`, `account_nonces`,
//! `published`, `live`, and `tips` state via `Ledger::handle_http`, then
//! submits the case's `Transaction` COSE envelope through `Ledger::handle_http`
//! and reads back `outcome`, `reason`, and `published` via wRPC.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use anyhow::{anyhow, bail};
use ed25519_dalek::SigningKey;
use http::StatusCode;
use serde_json::{Value, json};
use starstream_ledger::wrpc::bindings::starstream::ledger::transaction;
use starstream_ledger::{CoroutineId, Transaction, TransactionInput, TransactionOutput};

use crate::common::{
    KeyBook, assign_transaction_coroutines, could_not_apply, encode_transaction_envelope,
    final_answer, genesis_coroutine_id, hex_json, new_ledger, parse_bytes32, parse_event,
    parse_i128, parse_list_entries, parse_map_entries, parse_output_ref,
    parse_published_transaction, parse_set_entries, parse_snapshot, post_cose, rejected_answer,
    transaction_json, unwrap_variant, wrpc_client,
};

fn native_id(value: &Value) -> anyhow::Result<CoroutineId> {
    let fields = unwrap_variant(value, "Id").ok_or_else(|| anyhow!("expected coroutine Id"))?;
    Ok(CoroutineId {
        seed: parse_bytes32(&fields["seed"])?,
        index: u32::try_from(parse_i128(&fields["index"])?)?,
    })
}

pub async fn evaluate(inputs: &Value) -> anyhow::Result<Value> {
    let mut keybook = KeyBook::new();
    let admin_case = parse_bytes32(&inputs["admin"]).unwrap_or([0x42; 32]);
    let admin_sk = keybook.signing_key(admin_case);
    let admin_vk = admin_sk.verifying_key();

    let sub = unwrap_variant(&inputs["submission"], "Submit")
        .ok_or_else(|| anyhow!("expected Submit: {}", inputs["submission"]))?;

    // Check KRS-only out-of-width fields before building native Rust types.
    // Native `Transaction` / COSE enforces:
    // - 32-byte digest (computed by server from CBOR of Transaction)
    // - u32 input indices & 32-byte tx digests
    // - 32-byte output contract digests & Option<u32> lineage indices
    // - 32-byte Ed25519 signer keys & u64 nonces
    // - >= 1 COSE signature in `read_envelope` (`EnvelopeReadError::SignatureMissing`)!
    let signers_raw = parse_list_entries(&inputs["signers"])?;

    // Validate submit digest width (KRS checks `!ValidDigest(digest)` first).
    let submit_digest_case = match parse_bytes32(&sub["digest"]) {
        Ok(d) => d,
        Err(_) => {
            return Ok(could_not_apply(
                "Submit.digest is not 32 bytes; native Ledger computes SHA-256 digest from CBOR transaction",
            ));
        }
    };

    // Parse required_signers.
    let mut required_signers = BTreeSet::new();
    for s in parse_set_entries(&sub["required_signers"])? {
        let Ok(v) = u64::try_from(parse_i128(s)?) else {
            return Ok(could_not_apply("required_signer out of u64 range"));
        };
        required_signers.insert(v);
    }

    // Parse signers (if a signer key is not 32 bytes, send a COSE_Sign envelope
    // with that raw `kid` header to Ledger::handle_http so `verify_headers`
    // produces the real native `EnvelopeReadError::KeyIdFormat` rejection!).
    let mut signer_keys: Vec<SigningKey> = Vec::with_capacity(signers_raw.len());
    for s in signers_raw {
        match parse_bytes32(s) {
            Ok(k) => signer_keys.push(keybook.signing_key(k)),
            Err(_) => {
                let raw_kid = crate::common::parse_hex(s).unwrap_or_default();
                let ledger = new_ledger(admin_vk, Vec::new());
                let protected = coset::HeaderBuilder::new()
                    .algorithm(coset::iana::Algorithm::EdDSA)
                    .key_id(raw_kid)
                    .build();
                let sig = coset::CoseSignatureBuilder::new()
                    .protected(protected)
                    .build();
                use coset::TaggedCborSerializable as _;
                let env = coset::CoseSignBuilder::new()
                    .payload(Vec::new())
                    .add_signature(sig)
                    .build()
                    .to_tagged_vec()?;
                let (st, body) = post_cose(&ledger, env).await?;
                return Ok(classify_submit_error(st, &body));
            }
        }
    }

    // Parse nonces map (check u64 width).
    let mut sub_nonces: BTreeMap<[u8; 32], u64> = BTreeMap::new();
    for entry in parse_map_entries(&sub["nonces"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [key, nonce]"))?;
        let Ok(k) = parse_bytes32(&pair[0]) else {
            return Ok(could_not_apply("nonce key is not 32 bytes"));
        };
        let Ok(n) = u64::try_from(parse_i128(&pair[1])?) else {
            return Ok(could_not_apply(
                "nonce is outside u64 range (CBOR decode rejects before handle_transaction_post)",
            ));
        };
        sub_nonces.insert(keybook.verifying_key(k).to_bytes(), n);
    }

    // Parse inputs (check digest/index widths).
    let mut sub_inputs: Vec<TransactionInput> = Vec::new();
    for item in parse_list_entries(&sub["inputs"])? {
        match parse_output_ref(item) {
            Ok(r) => sub_inputs.push(r),
            Err(err) => {
                return Ok(could_not_apply(format!(
                    "input OutputRef out of native wire width ({err}); rejected at CBOR decode before handle_transaction_post"
                )));
            }
        }
    }

    // Parse outputs (check contract digest & lineage index widths).
    let mut sub_outputs: Vec<TransactionOutput> = Vec::new();
    for item in parse_list_entries(&sub["outputs"])? {
        match parse_snapshot(item) {
            Ok(o) => sub_outputs.push(o),
            Err(err) => {
                return Ok(could_not_apply(format!(
                    "output snapshot out of native wire width ({err}); rejected at CBOR decode before handle_transaction_post"
                )));
            }
        }
    }

    // Parse events.
    let mut sub_events = Vec::new();
    for item in parse_list_entries(&sub["events"])? {
        sub_events.push(parse_event(item)?);
    }

    // Parse initial PUBLISHED, LIVE, ACCOUNT_NONCES.
    let mut init_published: Vec<([u8; 32], Transaction)> = Vec::new();
    for entry in parse_map_entries(&inputs["published"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [digest, tx]"))?;
        let d = parse_bytes32(&pair[0])?;
        let tx = parse_published_transaction(&pair[1], &mut keybook)?;
        init_published.push((d, tx));
    }

    let supplied = unwrap_variant(&inputs["identities"], "Supplied");
    let mut genesis_ids = BTreeMap::new();
    let mut init_live: Vec<(TransactionInput, TransactionOutput)> = Vec::new();
    let mut live_refs: BTreeSet<TransactionInput> = BTreeSet::new();
    for entry in parse_map_entries(&inputs["live"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [ref, live]"))?;
        let r = parse_output_ref(&pair[0])?;
        let u = unwrap_variant(&pair[1], "Unspent")
            .ok_or_else(|| anyhow!("expected Unspent: {}", pair[1]))?;
        if supplied.is_some() {
            if r.transaction.is_some() {
                return Ok(could_not_apply(
                    "native identity setup requires genesis inputs",
                ));
            }
            let id = native_id(&u["coroutine"])?;
            if id.seed != genesis_coroutine_id(0).seed || genesis_ids.values().any(|i| *i == id) {
                return Ok(could_not_apply("invalid genesis identity"));
            }
            genesis_ids.insert(r.index, id);
        } else {
            parse_output_ref(&u["coroutine"])?;
        }
        let out = parse_snapshot(&u["output"])?;
        live_refs.insert(r.clone());
        init_live.push((r, out));
    }

    let mut init_nonces: Vec<([u8; 32], u64)> = Vec::new();
    for entry in parse_map_entries(&inputs["account_nonces"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected [key, nonce]"))?;
        let k = parse_bytes32(&pair[0])?;
        let n = u64::try_from(parse_i128(&pair[1])?)?;
        init_nonces.push((k, n));
    }

    // Build initial genesis outputs needed for:
    // 1. Live genesis outputs (`init_live` with `transaction == None`)
    // 2. Genesis inputs spent by `init_published` transactions
    let mut max_genesis: usize = 0;
    for (r, _) in &init_live {
        if r.transaction.is_none() {
            max_genesis = max_genesis.max(r.index as usize + 1);
        }
    }
    for (_, tx) in &init_published {
        for inp in &tx.inputs {
            if inp.transaction.is_none() {
                max_genesis = max_genesis.max(inp.index as usize + 1);
            }
        }
    }

    let placeholder_out = TransactionOutput {
        contract: [0xaa; 32],
        instance: "placeholder".into(),
        methods: BTreeSet::new(),
        storage: Box::new([]),
        state: Vec::new(),
        input: None,
        coroutine: CoroutineId::default(),
    };
    if max_genesis > crate::common::SETUP_SLOTS {
        return Ok(could_not_apply(
            "sparse genesis exceeds observer setup budget",
        ));
    }
    let mut seeded_genesis = vec![placeholder_out.clone(); max_genesis];

    // If a genesis output is live, put its exact snapshot there.
    for (r, out) in &init_live {
        if r.transaction.is_none() {
            seeded_genesis[r.index as usize] = out.clone();
        }
    }

    // Also, if a published transaction has a continued output referencing a genesis input,
    // make sure that genesis slot has matching `(contract, instance)`!
    for (_, tx) in &init_published {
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

    let mut output_coroutines: BTreeMap<TransactionInput, CoroutineId> = BTreeMap::new();
    for (index, out) in seeded_genesis.iter_mut().enumerate() {
        out.coroutine = genesis_ids
            .get(&(index as u32))
            .copied()
            .unwrap_or_else(|| genesis_coroutine_id(index));
        output_coroutines.insert(TransactionInput::genesis(index as u32), out.coroutine);
    }

    let ledger = new_ledger(admin_vk, seeded_genesis);

    // Track current nonce of every account we seed so setup transactions never collide.
    // We use a separate throwaway signer (`setup_sk`) for helper seeding transactions
    // whenever we don't want to bump a case account's nonce!
    let setup_sk = SigningKey::from_bytes(&[0x77; 32]);
    let setup_pk = setup_sk.verifying_key().to_bytes();
    let mut setup_nonce: u64 = 1;

    // Seed `init_published` transactions!
    let mut tx_digest_map: HashMap<[u8; 32], [u8; 32]> = HashMap::new();
    let mut current_nonces: HashMap<[u8; 32], u64> = HashMap::new();

    let spent = match crate::common::order_history(&mut init_published) {
        Ok(spent) => spent,
        Err(err) => return Ok(could_not_apply(err.to_string())),
    };
    if spent.iter().any(|input| live_refs.contains(input)) {
        return Ok(could_not_apply("recorded spend conflicts with live output"));
    }
    for (case_d, orig_tx) in &init_published {
        let mut tx = orig_tx.clone();
        for inp in &mut tx.inputs {
            if let Some(d) = inp.transaction
                && let Some(&real_d) = tx_digest_map.get(&d)
            {
                inp.transaction = Some(real_d);
            }
        }

        // Gather signers for `tx.nonces` (plus `admin_sk` if any input is Genesis!).
        let needs_admin = tx.inputs.iter().any(|i| i.transaction.is_none());
        let mut s_keys: Vec<SigningKey> = Vec::new();
        let mut seen_s: HashSet<[u8; 32]> = HashSet::new();

        if tx.nonces.is_empty() {
            if needs_admin {
                let n = current_nonces.entry(admin_vk.to_bytes()).or_insert(0);
                *n += 1;
                tx.nonces.insert(admin_vk.to_bytes(), *n);
                s_keys.push(admin_sk.clone());
                seen_s.insert(admin_vk.to_bytes());
            } else {
                tx.nonces.insert(setup_pk, setup_nonce);
                setup_nonce += 1;
                s_keys.push(setup_sk.clone());
                seen_s.insert(setup_pk);
            }
        } else {
            for (&real_k, &n) in &tx.nonces {
                let case_k = keybook.unmap(&real_k);
                if seen_s.insert(real_k) {
                    s_keys.push(keybook.signing_key(case_k));
                }
                current_nonces.insert(real_k, n);
            }
            if needs_admin && seen_s.insert(admin_vk.to_bytes()) {
                let n = current_nonces.entry(admin_vk.to_bytes()).or_insert(0);
                *n += 1;
                tx.nonces.insert(admin_vk.to_bytes(), *n);
                s_keys.push(admin_sk.clone());
            }
        }

        assign_transaction_coroutines(&mut tx, &output_coroutines);

        let env = encode_transaction_envelope(&s_keys, tx.clone())?;
        let (st, body) = post_cose(&ledger, env).await?;
        if st != StatusCode::CREATED {
            return Ok(could_not_apply(format!(
                "cannot replay transaction {} ({st}): {body}",
                hex::encode(case_d)
            )));
        }
        let real_d = tx.digest()?;
        for (idx, out) in tx.outputs.iter().enumerate() {
            output_coroutines.insert(TransactionInput::new(real_d, idx as u32), out.coroutine);
        }
        if tx_digest_map.values().any(|d| *d == real_d) {
            return Ok(could_not_apply("ambiguous published digest alias"));
        }
        tx_digest_map.insert(*case_d, real_d);
    }

    // Recorded child transactions take precedence over synthetic spends.
    for (case_d, orig_tx) in &init_published {
        let real_d = tx_digest_map[case_d];
        let mut to_spend = Vec::new();
        for idx in 0..orig_tx.outputs.len() {
            let r = TransactionInput::new(*case_d, idx as u32);
            if !live_refs.contains(&r) && !spent.contains(&r) {
                to_spend.push(TransactionInput::new(real_d, idx as u32));
            }
        }
        if !to_spend.is_empty() {
            let spend_tx = Transaction {
                inputs: to_spend,
                outputs: Vec::new(),
                events: Vec::new(),
                proof: Box::new([]),
                nonces: [(setup_pk, setup_nonce)].into_iter().collect(),
                required_signers: BTreeSet::new(),
            };
            setup_nonce += 1;
            let senv = encode_transaction_envelope(std::slice::from_ref(&setup_sk), spend_tx)?;
            let (sst, sbody) = post_cose(&ledger, senv).await?;
            if sst != StatusCode::CREATED {
                bail!("submit oracle setup spend non-live outputs failed ({sst}): {sbody}");
            }
        }
    }

    // Spend any genesis slots that were created as padding and are NOT in `live_refs`
    // (and weren't already spent by `init_published`).
    let mut genesis_to_spend = Vec::new();
    for idx in 0..max_genesis {
        let r = TransactionInput::genesis(idx as u32);
        if !live_refs.contains(&r) && !spent.contains(&r) {
            genesis_to_spend.push(r);
        }
    }
    if !genesis_to_spend.is_empty() {
        // Spending genesis requires admin signature; advance admin only if target nonce allows it,
        // wait: if `init_nonces` has admin_nonce == 0 we must NOT bump admin_nonce!
        let admin_target = init_nonces
            .iter()
            .find(|(k, _)| *k == admin_case)
            .map(|(_, n)| *n)
            .unwrap_or(0);
        let cur_admin = current_nonces
            .get(&admin_vk.to_bytes())
            .copied()
            .unwrap_or(0);
        if admin_target > cur_admin {
            let next_n = cur_admin + 1;
            let spend_tx = Transaction {
                inputs: genesis_to_spend,
                outputs: Vec::new(),
                events: Vec::new(),
                proof: Box::new([]),
                nonces: [(admin_vk.to_bytes(), next_n)].into_iter().collect(),
                required_signers: BTreeSet::new(),
            };
            current_nonces.insert(admin_vk.to_bytes(), next_n);
            let senv = encode_transaction_envelope(std::slice::from_ref(&admin_sk), spend_tx)?;
            let (sst, sbody) = post_cose(&ledger, senv).await?;
            if sst != StatusCode::CREATED {
                bail!("submit oracle setup spend genesis failed ({sst}): {sbody}");
            }
        }
    }

    // Seed any live Transaction outputs whose tx was not in `init_published`.
    let mut extra_live_txs: BTreeMap<[u8; 32], Vec<(u32, TransactionOutput)>> = BTreeMap::new();
    for (r, out) in &init_live {
        if let Some(d) = r.transaction
            && !tx_digest_map.contains_key(&d)
        {
            extra_live_txs
                .entry(d)
                .or_default()
                .push((r.index, out.clone()));
        }
    }
    for (case_d, outs) in extra_live_txs {
        let max_idx = outs.iter().map(|(i, _)| *i).max().unwrap_or(0) as usize;
        if max_idx >= crate::common::SETUP_SLOTS {
            return Ok(could_not_apply(
                "sparse output exceeds observer setup budget",
            ));
        }
        let mut outputs = vec![placeholder_out.clone(); max_idx + 1];
        for (i, mut o) in outs {
            o.input = None;
            outputs[i as usize] = o;
        }
        let mut tx = Transaction {
            inputs: Vec::new(),
            outputs,
            events: Vec::new(),
            proof: Box::new([]),
            nonces: [(setup_pk, setup_nonce)].into_iter().collect(),
            required_signers: BTreeSet::new(),
        };
        assign_transaction_coroutines(&mut tx, &output_coroutines);
        setup_nonce += 1;
        let env = encode_transaction_envelope(std::slice::from_ref(&setup_sk), tx.clone())?;
        let (st, body) = post_cose(&ledger, env).await?;
        if st != StatusCode::CREATED {
            bail!("submit oracle setup extra-live tx failed ({st}): {body}");
        }
        let real_d = tx.digest()?;
        for (idx, out) in tx.outputs.iter().enumerate() {
            output_coroutines.insert(TransactionInput::new(real_d, idx as u32), out.coroutine);
        }
        tx_digest_map.insert(case_d, real_d);
    }

    // Advance any accounts in `init_nonces` up to their exact initial `last_nonce`.
    for (case_k, target_n) in &init_nonces {
        let sk = keybook.signing_key(*case_k);
        let real_k = sk.verifying_key().to_bytes();
        let cur = current_nonces.get(&real_k).copied().unwrap_or(0);
        if *target_n > cur {
            let tx = Transaction {
                inputs: Vec::new(),
                outputs: Vec::new(),
                // Distinguish setup from an empty submission using the same nonce.
                events: vec![starstream_ledger::TransactionEvent {
                    abi_name: "oracle".into(),
                    name: "seed-nonce".into(),
                    params: Box::new([]),
                }],
                proof: Box::new([]),
                nonces: [(real_k, *target_n)].into_iter().collect(),
                required_signers: BTreeSet::new(),
            };
            let env = encode_transaction_envelope(&[sk], tx)?;
            let (st, body) = post_cose(&ledger, env).await?;
            if st != StatusCode::CREATED {
                bail!("submit oracle setup account nonce failed ({st}): {body}");
            }
            current_nonces.insert(real_k, *target_n);
        }
    }

    // Remap input tx digests in the target submission.
    let mapped_inputs: Vec<TransactionInput> = sub_inputs
        .into_iter()
        .map(|mut inp| {
            if let Some(d) = inp.transaction
                && let Some(&real_d) = tx_digest_map.get(&d)
            {
                inp.transaction = Some(real_d);
            }
            inp
        })
        .collect();

    let mut target_tx = Transaction {
        inputs: mapped_inputs,
        outputs: sub_outputs,
        events: sub_events,
        proof: Box::new([]),
        nonces: sub_nonces,
        required_signers,
    };
    if let Some(selected) = supplied {
        if parse_bytes32(&selected["seed"])? != starstream_ledger::coroutine_seed(&target_tx.nonces)
        {
            return Ok(could_not_apply(
                "expected seed differs from authenticated native nonces",
            ));
        }
        let ids = parse_list_entries(&selected["ids"])?;
        if ids.len() != target_tx.outputs.len() {
            return Ok(could_not_apply(
                "one supplied identity is required per output",
            ));
        }
        for (out, id) in target_tx.outputs.iter_mut().zip(ids) {
            out.coroutine = native_id(id)?;
        }
    } else {
        assign_transaction_coroutines(&mut target_tx, &output_coroutines);
    }
    let target_real_digest = target_tx.digest()?;

    // Submit the target COSE envelope to `Ledger::handle_http`!
    let target_env = encode_transaction_envelope(&signer_keys, target_tx.clone())?;
    let (status, body) = post_cose(&ledger, target_env).await?;

    if status == StatusCode::CREATED {
        // Read back published transactions via wRPC so `published-application-event-state`
        // projection compares the genuine stored transaction from the live Ledger!
        let mut published_entries: Vec<(Vec<u8>, Value)> = Vec::new();
        let mut client = wrpc_client(&ledger);

        let mut all_digests: Vec<([u8; 32], [u8; 32])> = init_published
            .iter()
            .filter_map(|(cd, _)| tx_digest_map.get(cd).map(|rd| (*cd, *rd)))
            .collect();
        all_digests.push((submit_digest_case, target_real_digest));

        for (case_d, real_d) in all_digests {
            let stored = transaction::get_transaction(&mut client, &real_d)
                .await?
                .map_err(|e| anyhow!("get_transaction after commit failed: {e:?}"))?;
            let tx = Transaction::from(stored);
            published_entries.push((
                case_d.to_vec(),
                transaction_json(&tx, &keybook, &tx_digest_map),
            ));
        }
        published_entries.sort_by(|a, b| a.0.cmp(&b.0));
        let published_json: Vec<Value> = published_entries
            .into_iter()
            .map(|(k, v)| json!([hex_json(&k), v]))
            .collect();

        return Ok(final_answer(json!({
            "outcome": "accepted",
            "reason": "",
            "published": published_json,
        })));
    }

    Ok(classify_submit_error(status, &body))
}

fn classify_submit_error(status: StatusCode, body: &str) -> Value {
    let reason = match status {
        StatusCode::BAD_REQUEST => {
            if body == "duplicate input" {
                "input-duplicate"
            } else if body == "transaction input index does not fit in usize" {
                "invalid-output-index"
            } else if body.starts_with("nonce for `")
                && body.ends_with("`, which did not sign the transaction")
            {
                "nonce-unsigned"
            } else if body.starts_with("signer `") && body.ends_with("` has no nonce") {
                "nonce-missing"
            } else if body.starts_with("output continues input ")
                && body.ends_with(", which does not exist")
            {
                "output-input-not-found"
            } else if body.starts_with("input ")
                && body.ends_with(" is continued by more than one output")
            {
                "output-input-duplicate"
            } else if body.starts_with("output continues input ")
                && body.ends_with(" with a different contract, instance or coroutine")
            {
                "output-coroutine-mismatch"
            } else if body.starts_with("output ")
                && body.ends_with(" creates a coroutine with another seed or a duplicate index")
            {
                "output-coroutine-invalid"
            } else if body == "protected `kid` header must be a raw 32-byte Ed25519 public key" {
                "invalid-signer-key"
            } else if body == "envelope must contain at least one signature" {
                return could_not_apply(
                    "native HTTP COSE_Sign requires >= 1 signature (EnvelopeReadError::SignatureMissing), whereas KRS submit permits empty SIGNERS",
                );
            } else {
                return could_not_apply(format!("unexpected native Submit 400: {body}"));
            }
        }
        StatusCode::CONFLICT => {
            if body.starts_with("transaction `") && body.ends_with("` already exists") {
                "already-exists"
            } else if body.starts_with("nonce of `") && body.contains(" must be higher than ") {
                "nonce-too-low"
            } else {
                return could_not_apply(format!("unexpected native Submit 409: {body}"));
            }
        }
        StatusCode::NOT_FOUND if body == "input not found" => "input-not-found",
        StatusCode::FORBIDDEN if body == "input not authorized" => "input-unauthorized",
        _ => {
            return could_not_apply(format!("unexpected native Submit ({status}): {body}"));
        }
    };

    rejected_answer("crate::submit::rejected", reason)
}
