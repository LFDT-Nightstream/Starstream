//! Replay a source-backed signer and token statement against the pinned specification.

use anyhow::{Context, Result, bail, ensure};
use serde_json::{Value, json};
use starstream_interleaving_spec::{
    QuintError, QuintVerifier, Step, StorageKind, Trace, TransactionStatement,
};

use super::mixed_token_trace::capture_loaded;

pub(super) async fn observe_native(inputs: &Value) -> Result<Value> {
    let captured = capture_loaded(inputs, "confirm-payment", None).await?;
    check(&captured.transaction.trace, &captured.transaction.statement)
}

pub(super) fn observe_trace(inputs: &Value) -> Result<Value> {
    let trace = serde_json::from_value(inputs["steps"].clone())?;
    let statement = serde_json::from_value(inputs["statement"].clone())?;
    check(&trace, &statement)
}

fn expect_rejection(
    verifier: &QuintVerifier,
    trace: &Trace,
    statement: &TransactionStatement,
    expected: usize,
    mutation: &str,
) -> Result<()> {
    match verifier.verify_transaction(trace, statement) {
        Err(QuintError::RejectedStep { index, .. }) if index == expected => Ok(()),
        Err(error) => Err(error).with_context(|| {
            format!(
                "{mutation}: expected rejection at {:?} (step {expected})",
                trace.0[expected]
            )
        }),
        Ok(()) => bail!("{mutation}: Quint accepted the changed transaction"),
    }
}

fn check(trace: &Trace, statement: &TransactionStatement) -> Result<Value> {
    let verifier = QuintVerifier::new()?;
    verifier
        .verify_transaction(trace, statement)
        .context("baseline signed token transaction")?;

    let [input] = statement.input_tokens.as_slice() else {
        bail!("expected one loaded token input");
    };
    let [output] = statement.output_tokens.as_slice() else {
        bail!("expected one retained token output");
    };
    ensure!(
        output.token == 0 && output.owner == input.owner && output.storage == input.storage,
        "expected the loaded token to retain its owner and storage"
    );
    let mut assertions = trace
        .0
        .iter()
        .enumerate()
        .filter_map(|(index, step)| match step {
            Step::AssertSignedBy { key } => Some((index, *key)),
            _ => None,
        });
    let (assertion, signer) = assertions.next().context("expected one signer assertion")?;
    ensure!(
        assertions.next().is_none() && statement.signers == [signer].into_iter().collect(),
        "expected the signer asserted by the entry script"
    );
    let setter = trace
        .0
        .iter()
        .position(|step| {
            matches!(
                step,
                Step::SetStorage {
                    kind: StorageKind::Token { .. },
                    ..
                }
            )
        })
        .context("expected the token input storage setter")?;
    let getter = trace
        .0
        .iter()
        .position(|step| matches!(step, Step::GetTokenStorage { .. }))
        .context("expected the token output storage getter")?;

    let mut missing_input = trace.clone();
    missing_input.0.remove(setter);
    let begin = missing_input
        .0
        .iter()
        .position(|step| matches!(step, Step::BeginExecution { .. }))
        .context("expected transaction entry")?;
    expect_rejection(
        &verifier,
        &missing_input,
        statement,
        begin,
        "missing token input setter",
    )?;

    let mut missing_signer = statement.clone();
    missing_signer.signers.remove(&signer);
    expect_rejection(
        &verifier,
        trace,
        &missing_signer,
        assertion,
        "missing signer",
    )?;

    let mut wrong_id = statement.clone();
    wrong_id.output_tokens[0].token = 1;
    expect_rejection(&verifier, trace, &wrong_id, getter, "wrong output token ID")?;

    Ok(json!({
        "end": "final",
        "cells": {
            "input_tokens": [{ "Input": input }],
            "output_tokens": [{ "Output": { "id": output.token, "owner": output.owner, "storage": output.storage } }],
            "asserted_signers": [signer],
            "statement_signers": statement.signers,
            "replayed": true,
            "missing_token_input_rejected": true,
            "missing_signer_rejected": true,
            "wrong_token_id_rejected": true,
        },
        "readings": [],
    }))
}
