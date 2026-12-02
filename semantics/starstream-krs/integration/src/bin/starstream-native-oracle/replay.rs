//! Schedule projected instance steps with the existing interleaving specification.

use serde::{Deserialize, Serialize};
use starstream_interleaving_spec::{
    MethodHash, QuintError, QuintVerifier, Step, Trace, TransactionStatement,
    interleaver::{InterleavedTransaction, InterleavingError, interleave_transaction_with_inputs},
};

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Input {
    instances: Vec<Trace>,
    input_methods: Vec<Vec<MethodHash>>,
    #[serde(default)]
    input_token_owners: Vec<u32>,
    #[serde(default)]
    verify: bool,
}

#[derive(Serialize)]
pub(super) struct Output {
    steps: Trace,
    statement: TransactionStatement,
    coordinators: Vec<usize>,
    utxos: Vec<usize>,
    tokens: Vec<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    replay: Option<Replay>,
}

#[derive(Serialize)]
#[serde(tag = "outcome", rename_all = "snake_case")]
enum Replay {
    Verified {
        removed_finalization_rejected: bool,
        #[serde(skip_serializing_if = "Option::is_none")]
        token_finalization: Option<TokenFinalization>,
    },
    Rejected { reason: String },
    Unavailable { reason: String },
}

#[derive(Serialize)]
struct TokenFinalization {
    missing_output_rejected: bool,
    wrong_id_rejected: bool,
    wrong_owner_rejected: bool,
    wrong_interface_rejected: bool,
    wrong_storage_rejected: bool,
}

pub(super) fn interleave(input: Input) -> Result<Output, InterleavingError> {
    let InterleavedTransaction { trace, statement, coordinators, utxos, tokens, .. } =
        interleave_transaction_with_inputs(
            &input.instances,
            &input.input_methods,
            &input.input_token_owners,
        )?;
    let replay = input.verify.then(|| verify(&trace, &statement));
    Ok(Output {
        steps: trace,
        statement,
        coordinators: coordinators.into_iter().map(|index| index.0).collect(),
        utxos: utxos.into_iter().map(|index| index.0).collect(),
        tokens: tokens.into_iter().map(|index| index.0).collect(),
        replay,
    })
}

fn semantic_rejection(error: &QuintError) -> bool {
    matches!(error, QuintError::RejectedStep { .. } | QuintError::IncompleteExecution(..))
}

fn rejects(
    verifier: &QuintVerifier,
    trace: &Trace,
    statement: &TransactionStatement,
) -> Result<bool, QuintError> {
    match verifier.verify_transaction(trace, statement) {
        Ok(()) => Ok(false),
        Err(error) if semantic_rejection(&error) => Ok(true),
        Err(error) => Err(error),
    }
}

fn token_finalization(
    verifier: &QuintVerifier,
    trace: &Trace,
    statement: &TransactionStatement,
) -> Result<Option<TokenFinalization>, Box<dyn std::error::Error>> {
    let Some(output) = statement.output_tokens.first() else {
        return Ok(None);
    };
    let mut changed_statement = statement.clone();
    changed_statement.output_tokens.remove(0);
    let missing_output_rejected = rejects(verifier, trace, &changed_statement)?;
    changed_statement.output_tokens = statement.output_tokens.clone();
    changed_statement.output_tokens[0].token ^= 1;
    let wrong_id_rejected = rejects(verifier, trace, &changed_statement)?;
    changed_statement.output_tokens[0] = output.clone();
    changed_statement.output_tokens[0].owner ^= 1;
    let wrong_owner_rejected = rejects(verifier, trace, &changed_statement)?;
    changed_statement.output_tokens[0] = output.clone();
    changed_statement.output_tokens[0].storage.0[0] ^= 1;
    let wrong_storage_rejected = rejects(verifier, trace, &changed_statement)?;

    let mut changed_trace = trace.clone();
    let Some(Step::GetTokenStorage { interface, .. }) = changed_trace.0.iter_mut()
        .find(|step| matches!(step, Step::GetTokenStorage { .. })) else {
        return Err("the token output has no final storage read".into());
    };
    *interface ^= 1;
    let wrong_interface_rejected = rejects(verifier, &changed_trace, statement)?;
    Ok(Some(TokenFinalization {
        missing_output_rejected,
        wrong_id_rejected,
        wrong_owner_rejected,
        wrong_interface_rejected,
        wrong_storage_rejected,
    }))
}

fn verify(trace: &Trace, statement: &TransactionStatement) -> Replay {
    let verifier = match QuintVerifier::new() {
        Ok(verifier) => verifier,
        Err(error) => return Replay::Unavailable { reason: error.to_string() },
    };
    if let Err(error) = verifier.verify_transaction(trace, statement) {
        return if semantic_rejection(&error) {
            Replay::Rejected { reason: error.to_string() }
        } else {
            Replay::Unavailable { reason: error.to_string() }
        };
    }
    let Some(last) = trace.0.iter().rposition(|step| matches!(step, Step::FinalizeCoordinator)) else {
        return Replay::Unavailable { reason: "the assembled trace has no coordinator finalization".into() };
    };
    let mut mutated = trace.clone();
    mutated.0.remove(last);
    let checked = (|| {
        Ok::<_, Box<dyn std::error::Error>>(Replay::Verified {
            removed_finalization_rejected: rejects(&verifier, &mutated, statement)?,
            token_finalization: token_finalization(&verifier, trace, statement)?,
        })
    })();
    checked.unwrap_or_else(|error| Replay::Unavailable { reason: error.to_string() })
}
