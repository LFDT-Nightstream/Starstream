//! Observe signer collection and statement binding through the native ledger.

use std::collections::{BTreeMap, HashMap};

use anyhow::{Context, Result, bail, ensure};
use bytes::Bytes;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_interleaving_spec::lean::{VerificationError, verify_transaction};
use starstream_interleaving_spec::{Step, Trace, TransactionStatement};
use starstream_ledger::client::runtime::{Client, Ctx, call_coordination_script, compile_contract};
use starstream_ledger::{Transaction, TransactionInput, TransactionOutput};
use wasmtime::{Engine, Store};
use wasmtime_wizer::Wizer;

use super::proving_harness::compile_component;

struct Fixture<'a> {
    component: &'a [u8],
    previous: Option<&'a Transaction>,
}

impl Client for Fixture<'_> {
    async fn get_contract(&self, digest: [u8; 32]) -> Result<Bytes> {
        ensure!(
            digest == <[u8; 32]>::from(Sha256::digest(self.component)),
            "unknown fixture contract"
        );
        Ok(Bytes::copy_from_slice(self.component))
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> Result<TransactionOutput> {
        let previous = self.previous.context("missing fixture transaction")?;
        let digest = previous.digest()?;
        ensure!(input.transaction == digest, "unknown fixture transaction");
        previous
            .outputs
            .get(input.index as usize)
            .cloned()
            .context("unknown fixture output")
    }
}

fn verify_signer_removal(trace: &Trace, statement: &TransactionStatement) -> Result<(u64, usize)> {
    verify_transaction(trace, statement)?;
    let mut omitted = statement.clone();
    let removed = omitted
        .signers
        .pop_first()
        .context("fixture statement has no signer")?;
    match verify_transaction(trace, &omitted) {
        Err(VerificationError::RejectedStep { index })
            if trace.0.get(index) == Some(&Step::AssertSignedBy { key: removed }) =>
        {
            Ok((removed, index))
        }
        Err(error) => Err(error.into()),
        Ok(()) => bail!("Lean accepted the statement with its signer removed"),
    }
}

pub(super) fn verify_projection(inputs: &Value) -> Result<Value> {
    let trace =
        serde_json::from_value(inputs["steps"].clone()).context("expected an interleaved trace")?;
    let statement = serde_json::from_value(inputs["statement"].clone())
        .context("expected an interleaved statement")?;
    let (removed_signer, rejected_step) = verify_signer_removal(&trace, &statement)?;
    Ok(json!({ "removed_signer": removed_signer, "rejected_step": rejected_step }))
}

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let encoded = inputs["source"]["$hex"]
        .as_str()
        .context("expected fixture source bytes")?;
    let source = String::from_utf8(hex::decode(encoded)?)?;
    let create = inputs["create_export"]
        .as_str()
        .context("expected a creation export")?;
    let spend = inputs["spend_export"]
        .as_str()
        .context("expected a spend export")?;

    let component = compile_component(&source)?;
    let setup = Fixture {
        component: &component,
        previous: None,
    };
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let wizer = Wizer::new();
    let mut imports = HashMap::new();
    let digest = Sha256::digest(&component).into();
    let contract =
        compile_contract(&setup, &engine, &wizer, &component, &digest, &mut imports).await?;
    let (created, call) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &setup,
        &wizer,
        &contract,
        &component,
        &contract.get_coordination_script(create)?,
        &mut imports,
        vec![],
        BTreeMap::new(),
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    call?;
    ensure!(created.outputs.len() == 1, "fixture must create one output");

    let input = TransactionInput::new(created.digest()?, 0);
    let client = Fixture {
        component: &component,
        previous: Some(&created),
    };
    let (spent, call) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &client,
        &wizer,
        &contract,
        &component,
        &contract.get_coordination_script(spend)?,
        &mut imports,
        vec![input.clone().into()],
        BTreeMap::new(),
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    let transaction = call?.execution.transaction;
    let asserted = transaction
        .trace
        .0
        .iter()
        .filter_map(|step| match step {
            Step::AssertSignedBy { key } => Some(*key),
            _ => None,
        })
        .collect::<Vec<_>>();

    let (removed_signer, rejected_step) =
        verify_signer_removal(&transaction.trace, &transaction.statement)?;

    Ok(json!({
        "end": "final",
        "cells": {
            "consumed_created_output": spent.inputs == [input],
            "output_count": spent.outputs.len(),
            "required_signers": spent.required_signers,
            "statement_signers": transaction.statement.signers,
            "asserted_signers": asserted,
            "removed_signer": removed_signer,
            "rejected_step": rejected_step,
        },
        "readings": [],
    }))
}
