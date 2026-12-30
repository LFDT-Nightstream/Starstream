//! Verify mutations of a captured transaction at its first token storage getter.

use anyhow::{Context, Result, bail, ensure};
use serde_json::{Value, json};
use starstream_interleaving_spec::{
    Out, QuintError, QuintVerifier, Step, Trace, TransactionStatement,
};

use super::{mixed_token_trace, token_trace};

pub(super) async fn observe_native(inputs: &Value) -> Result<Value> {
    if inputs.get("token_source").is_none() {
        let captured = token_trace::capture(&json!({
            "source": inputs["payment_source"],
            "script": inputs["script"],
            "extension": inputs["extension"],
        }))
        .await?;
        check(&captured.transaction.trace, &captured.transaction.statement)
    } else {
        let captured = mixed_token_trace::capture(inputs).await?;
        check(&captured.transaction.trace, &captured.transaction.statement)
    }
}

pub(super) fn observe_trace(inputs: &Value) -> Result<Value> {
    let trace = serde_json::from_value(inputs["steps"].clone())?;
    let statement = serde_json::from_value(inputs["statement"].clone())?;
    check(&trace, &statement)
}

fn expect_getter_rejection(
    verifier: &QuintVerifier,
    trace: &Trace,
    statement: &TransactionStatement,
    getter: usize,
    mutation: &str,
) -> Result<()> {
    match verifier.verify_transaction(trace, statement) {
        Err(QuintError::RejectedStep { index, step, .. })
            if index == getter && matches!(*step, Step::GetTokenStorage { .. }) =>
        {
            Ok(())
        }
        Ok(()) => bail!("{mutation} replay unexpectedly succeeded"),
        Err(error) => Err(error).with_context(|| {
            format!("{mutation} must first reject at GetTokenStorage at step {getter}")
        }),
    }
}

fn without_attachment(trace: &Trace, getter: usize) -> Result<(Trace, usize)> {
    let mut attachments = trace.0[..getter]
        .windows(4)
        .enumerate()
        .filter_map(|(index, steps)| {
            matches!(
                steps,
                [
                    Step::Attach { .. },
                    Step::EnterAttach { .. },
                    Step::Return { .. },
                    Step::ReceiveCallResult { .. }
                ]
            )
            .then_some(index)
        });
    let start = attachments
        .next()
        .context("expected the mint fixture's attachment call")?;
    ensure!(
        attachments.next().is_none(),
        "the mint fixture must have a single attachment call"
    );
    let mut changed = trace.clone();
    changed.0.drain(start..start + 4);
    Ok((changed, getter - 4))
}

fn check(trace: &Trace, statement: &TransactionStatement) -> Result<Value> {
    let verifier = QuintVerifier::new()?;
    verifier
        .verify_transaction(trace, statement)
        .context("baseline token replay")?;

    let output = statement
        .output_tokens
        .first()
        .context("expected a token output")?;
    let getter = trace
        .0
        .iter()
        .position(|step| matches!(step, Step::GetTokenStorage { .. }))
        .context("expected a token storage getter")?;
    let loaded = (output.token as usize) < statement.input_tokens.len();
    let missing_owner = if loaded {
        // A loaded token receives its owner from the input statement at SetStorage.
        // The pinned Quint selector exercises an ownerless loaded state directly.
        "RequiresStateMutation"
    } else {
        ensure!(
            statement.input_tokens.is_empty() && statement.output_tokens.len() == 1,
            "missing-owner trace mutation expects the single minted token"
        );
        let (changed, getter) = without_attachment(trace, getter)?;
        expect_getter_rejection(&verifier, &changed, statement, getter, "missing owner")?;
        "RejectedAtGetter"
    };

    let mut wrong_owner = statement.clone();
    wrong_owner.output_tokens[0].owner ^= 1;
    expect_getter_rejection(&verifier, trace, &wrong_owner, getter, "wrong owner")?;

    let mut wrong_interface = trace.clone();
    let Step::GetTokenStorage { token_type_id, .. } = &mut wrong_interface.0[getter] else {
        unreachable!("getter index was determined by its step kind");
    };
    *token_type_id ^= 1;
    expect_getter_rejection(
        &verifier,
        &wrong_interface,
        statement,
        getter,
        "wrong interface",
    )?;

    let mut wrong_storage = trace.clone();
    let Step::GetTokenStorage {
        storage: Out(storage),
        ..
    } = &mut wrong_storage.0[getter]
    else {
        unreachable!("getter index was determined by its step kind");
    };
    storage.0[0] ^= 1;
    expect_getter_rejection(
        &verifier,
        &wrong_storage,
        statement,
        getter,
        "wrong storage",
    )?;

    Ok(json!({
        "end": "final",
        "cells": {
            "token": output.token,
            "loaded": loaded,
            "getter_index": getter,
            "missing_owner": missing_owner,
            "wrong_owner": true,
            "wrong_interface": true,
            "wrong_storage": true,
        },
        "readings": [],
    }))
}
