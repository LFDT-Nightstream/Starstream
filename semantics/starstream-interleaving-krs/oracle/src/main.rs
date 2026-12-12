//! Proof-free native oracle for the Starstream interleaving boundaries.

use std::collections::{BTreeMap, BTreeSet};
use std::io;

use neo_application::event_commitment::{EventCommitmentState, fold_blocks};
use neo_math::F;
use p3_field::PrimeField64;
use serde::Deserialize;
use serde_json::{Value, json};
use starstream_interleaving_prover::{
    Error, TraceCommitments, Unsatisfied, transaction_commitment,
};
use starstream_interleaving_spec::interleaver::{
    InterleavingError, interleave_execution_only, interleave_transaction_with_inputs,
};
use starstream_interleaving_spec::{
    EntryCall, InputToken, InputUtxo, MethodHash, MethodSelector, OutputToken, OutputUtxo,
    QuintError, QuintVerifier, StarstreamValue, Trace, TransactionStatement,
};

#[derive(Deserialize)]
struct RawEntry {
    #[serde(default)]
    resource_ids: Option<Vec<i128>>,
    script: Vec<i128>,
    arguments: Vec<i128>,
}

#[derive(Deserialize)]
struct RawInputUtxo {
    storage: Vec<i128>,
    methods: Vec<Vec<i128>>,
}

#[derive(Deserialize)]
struct RawInputToken {
    owner: i128,
    storage: Vec<i128>,
}

#[derive(Deserialize)]
struct RawOutputUtxo {
    utxo: i128,
    storage: Vec<i128>,
    methods: Vec<Vec<i128>>,
}

#[derive(Deserialize)]
struct RawOutputToken {
    token: i128,
    owner: i128,
    storage: Vec<i128>,
}

#[derive(Deserialize)]
struct RawStatement {
    entry: RawEntry,
    inputs: Vec<RawInputUtxo>,
    input_tokens: Vec<RawInputToken>,
    outputs: Vec<RawOutputUtxo>,
    output_tokens: Vec<RawOutputToken>,
    signers: Vec<i128>,
}

#[derive(Deserialize)]
struct RawCommitmentInput {
    statement: RawStatement,
    trace_commitments: BTreeMap<String, Vec<i128>>,
}

#[derive(Deserialize)]
struct ScheduleInput {
    #[serde(default)]
    mode: Option<String>,
    processes: Vec<Trace>,
    #[serde(default)]
    input_methods: Vec<Vec<MethodHash>>,
    #[serde(default)]
    input_token_owners: Vec<i128>,
}

fn to_u32(value: i128) -> Option<u32> {
    u32::try_from(value).ok()
}

fn to_u64(value: i128) -> Option<u64> {
    u64::try_from(value).ok()
}

fn to_value(words: &[i128]) -> Option<StarstreamValue> {
    let words: [i128; 4] = words.try_into().ok()?;
    let mut out = [0u64; 4];
    for (slot, word) in out.iter_mut().zip(words) {
        *slot = to_u64(word)?;
    }
    Some(StarstreamValue(out))
}

fn to_root(words: &[i128]) -> Option<[u64; 4]> {
    to_value(words).map(|v| v.0)
}

fn to_resource_ids(words: &[i128]) -> Option<[u32; 4]> {
    let words: [i128; 4] = words.try_into().ok()?;
    let mut out = [0u32; 4];
    for (slot, word) in out.iter_mut().zip(words) {
        *slot = to_u32(word)?;
    }
    Some(out)
}

fn to_method(words: &[i128]) -> Option<MethodSelector> {
    let words: [i128; 8] = words.try_into().ok()?;
    let mut out = [0u32; 8];
    for (slot, word) in out.iter_mut().zip(words) {
        *slot = to_u32(word)?;
    }
    Some(MethodSelector(out))
}

fn parse_commitment_input(
    raw: RawCommitmentInput,
) -> Result<(TransactionStatement, TraceCommitments), Unsatisfied> {
    // Check token-record domain before commitment-level domain to match
    // verifier error precedence (`check_token_records` precedes layout checks).
    let mut commitment_invalid = false;

    let mut input_tokens = Vec::with_capacity(raw.statement.input_tokens.len());
    for token in raw.statement.input_tokens {
        let owner = to_u32(token.owner).ok_or(Unsatisfied::TransactionStatement)?;
        let storage = match to_value(&token.storage) {
            Some(storage) => storage,
            None => {
                commitment_invalid = true;
                StarstreamValue::UNIT_VALUE
            }
        };
        input_tokens.push(InputToken { owner, storage });
    }

    let mut output_tokens = Vec::with_capacity(raw.statement.output_tokens.len());
    for token in raw.statement.output_tokens {
        let index = to_u32(token.token).ok_or(Unsatisfied::TransactionStatement)?;
        let owner = to_u32(token.owner).ok_or(Unsatisfied::TransactionStatement)?;
        let storage = to_value(&token.storage).ok_or(Unsatisfied::TransactionStatement)?;
        output_tokens.push(OutputToken {
            token: index,
            owner,
            storage,
        });
    }

    if commitment_invalid {
        return Err(Unsatisfied::TransactionCommitment);
    }

    let resource_ids = match raw.statement.entry.resource_ids.as_deref() {
        Some(words) => to_resource_ids(words).ok_or(Unsatisfied::TransactionCommitment)?,
        None => [0; 4],
    };
    let entry = EntryCall {
        resource_ids,
        script: to_method(&raw.statement.entry.script).ok_or(Unsatisfied::TransactionCommitment)?,
        arguments: to_value(&raw.statement.entry.arguments)
            .ok_or(Unsatisfied::TransactionCommitment)?,
    };

    let mut inputs = Vec::with_capacity(raw.statement.inputs.len());
    for input in raw.statement.inputs {
        let storage = to_value(&input.storage).ok_or(Unsatisfied::TransactionCommitment)?;
        let methods = input
            .methods
            .iter()
            .map(|m| to_method(m).ok_or(Unsatisfied::TransactionCommitment))
            .collect::<Result<Vec<_>, _>>()?;
        inputs.push(InputUtxo { storage, methods });
    }

    let mut outputs = Vec::with_capacity(raw.statement.outputs.len());
    for output in raw.statement.outputs {
        let utxo = to_u32(output.utxo).ok_or(Unsatisfied::TransactionCommitment)?;
        let storage = to_value(&output.storage).ok_or(Unsatisfied::TransactionCommitment)?;
        let methods = output
            .methods
            .iter()
            .map(|m| to_method(m).ok_or(Unsatisfied::TransactionCommitment))
            .collect::<Result<Vec<_>, _>>()?;
        outputs.push(OutputUtxo {
            utxo,
            storage,
            methods,
        });
    }

    let mut signers = BTreeSet::new();
    for signer in raw.statement.signers {
        signers.insert(to_u64(signer).ok_or(Unsatisfied::TransactionCommitment)?);
    }

    let mut trace_commitments = TraceCommitments::new();
    for (key, root) in raw.trace_commitments {
        let packed = key
            .parse::<u32>()
            .map_err(|_| Unsatisfied::TransactionCommitment)?;
        let words = to_root(&root).ok_or(Unsatisfied::TransactionCommitment)?;
        trace_commitments.insert(packed, words);
    }

    Ok((
        TransactionStatement {
            input_tokens,
            output_tokens,
            signers,
            entry,
            inputs,
            outputs,
        },
        trace_commitments,
    ))
}

/// Fold the model's already framed transcript without reconstructing any records.
fn digest_blocks(blocks: Vec<[u64; 8]>) -> Result<[u64; 4], Box<dyn std::error::Error>> {
    if blocks.is_empty() || blocks.iter().flatten().any(|&word| word >= F::ORDER_U64) {
        return Err("expected a nonempty transcript of canonical field words".into());
    }
    let blocks: Vec<_> = blocks.into_iter().map(|block| block.map(F::new)).collect();
    let digest = fold_blocks(EventCommitmentState::default(), &blocks).canonical_u64();
    Ok(digest)
}

// Each input is a process-local trace. Transaction-only steps belong to
// the statement transcript and must never enter an instance commitment.
fn trace_roots() -> Result<Value, Box<dyn std::error::Error>> {
    let traces: BTreeMap<u32, Trace> = serde_json::from_reader(io::stdin().lock())?;
    let mut roots = BTreeMap::new();
    for (packed, trace) in traces {
        if starstream_interleaving_prover::CoroutineId::from_packed(packed).is_none() {
            return Err("reserved coroutine tag".into());
        }
        let mut blocks = Vec::new();
        for step in &trace.0 {
            let event = starstream_interleaving_spec::events::encode(step);
            if event.is_empty() {
                return Err("unexpected transaction step in instance trace".into());
            }
            blocks.extend(event);
        }
        roots.insert(packed, digest_blocks(blocks)?);
    }
    Ok(json!(roots))
}

fn run_commitment() -> Result<Value, Box<dyn std::error::Error>> {
    let raw: RawCommitmentInput = serde_json::from_reader(io::stdin().lock())?;
    let answer = match parse_commitment_input(raw) {
        Ok((statement, trace_commitments)) => {
            match transaction_commitment(&statement, &trace_commitments) {
                Ok(digest) => json!({ "digest": digest }),
                Err(Error::Unsatisfied(Unsatisfied::TransactionStatement)) => {
                    json!({ "refused": "TransactionStatement" })
                }
                Err(Error::Unsatisfied(Unsatisfied::TransactionCommitment)) => {
                    json!({ "refused": "TransactionCommitment" })
                }
                Err(other) => return Err(other.into()),
            }
        }
        Err(Unsatisfied::TransactionStatement) => json!({ "refused": "TransactionStatement" }),
        Err(Unsatisfied::TransactionCommitment) => json!({ "refused": "TransactionCommitment" }),
        Err(other) => return Err(Error::from(other).into()),
    };
    Ok(answer)
}

fn interleaving_error_json(error: InterleavingError) -> Value {
    match error {
        InterleavingError::InputTokenOwners => json!({ "kind": "InputTokenOwners" }),
        InterleavingError::DetachedOutputToken => json!({ "kind": "DetachedOutputToken" }),
        InterleavingError::TooManyTokens => json!({ "kind": "TooManyTokens" }),
        InterleavingError::InvalidAttachment => json!({ "kind": "InvalidAttachment" }),
        InterleavingError::MissingEntry => json!({ "kind": "MissingEntry" }),
        InterleavingError::MissingCoordinatorTrace { caller, step_index } => json!({
            "kind": "MissingCoordinatorTrace",
            "caller": caller.0,
            "step_index": step_index,
        }),
        InterleavingError::InvalidEffectDispatch => json!({ "kind": "InvalidEffectDispatch" }),
        InterleavingError::UnhandledEffect { effect } => json!({
            "kind": "UnhandledEffect",
            "effect": effect.0,
        }),
        InterleavingError::MissingStorageLoad { process } => json!({
            "kind": "MissingStorageLoad",
            "process": process.0,
        }),
        InterleavingError::MissingEntrypoint => json!({ "kind": "MissingEntrypoint" }),
        InterleavingError::UnexpectedEndOfTrace { process } => json!({
            "kind": "UnexpectedEndOfTrace",
            "process": process.0,
        }),
        InterleavingError::ConstructorResumeWithoutPendingCall { process } => json!({
            "kind": "ConstructorResumeWithoutPendingCall",
            "process": process.0,
        }),
        InterleavingError::ConstructorAlreadyPending { caller, target } => json!({
            "kind": "ConstructorAlreadyPending",
            "caller": caller.0,
            "target": target.0,
        }),
        InterleavingError::MissingConstructorTrace { caller, step_index } => json!({
            "kind": "MissingConstructorTrace",
            "caller": caller.0,
            "step_index": step_index,
        }),
        InterleavingError::DuplicateResource { holder, resource } => json!({
            "kind": "DuplicateResource",
            "holder": holder.0,
            "resource": resource.0,
        }),
        InterleavingError::TokenMethodTarget { holder, resource } => json!({
            "kind": "TokenMethodTarget",
            "holder": holder.0,
            "resource": resource.0,
        }),
        InterleavingError::UnknownResource { holder, resource } => json!({
            "kind": "UnknownResource",
            "holder": holder.0,
            "resource": resource.0,
        }),
        InterleavingError::ReturnWithoutCaller { process } => json!({
            "kind": "ReturnWithoutCaller",
            "process": process.0,
        }),
        InterleavingError::UnconsumedSteps {
            process,
            next_step_index,
            remaining,
        } => json!({
            "kind": "UnconsumedSteps",
            "process": process.0,
            "next_step_index": next_step_index,
            "remaining": remaining,
        }),
        InterleavingError::UnassignedProcessTrace { process } => json!({
            "kind": "UnassignedProcessTrace",
            "process": process.0,
        }),
        InterleavingError::UnexpectedTransactionStep {
            process,
            step_index,
        } => json!({
            "kind": "UnexpectedTransactionStep",
            "process": process.0,
            "step_index": step_index,
        }),
        InterleavingError::MissingStorageRead { process, remaining } => json!({
            "kind": "MissingStorageRead",
            "process": process.0,
            "remaining": remaining,
        }),
        InterleavingError::TooManyUtxos => json!({ "kind": "TooManyUtxos" }),
        InterleavingError::InvalidCallResources => json!({ "kind": "InvalidCallResources" }),
    }
}

fn run_schedule() -> Result<Value, Box<dyn std::error::Error>> {
    let input: ScheduleInput = serde_json::from_reader(io::stdin().lock())?;
    let answer = if input.mode.as_deref() == Some("execution") {
        match interleave_execution_only(&input.processes) {
            Ok(trace) => json!({ "execution_accepted": trace }),
            Err(error) => json!({ "rejected": interleaving_error_json(error) }),
        }
    } else {
        // Out-of-u32-range owners (such as negative test probes) are mapped to
        // u32::MAX so schedule_execution and earlier finalization checks keep
        // their native precedence before token owner bounds are checked.
        let owners: Vec<u32> = input
            .input_token_owners
            .iter()
            .map(|&owner| u32::try_from(owner).unwrap_or(u32::MAX))
            .collect();
        match interleave_transaction_with_inputs(&input.processes, &input.input_methods, &owners) {
            Ok(tx) => json!({
                "accepted": {
                    "execution": tx.execution,
                    "trace": tx.trace,
                    "statement": tx.statement,
                    "coordinators": tx.coordinators.iter().map(|p| p.0).collect::<Vec<_>>(),
                    "utxos": tx.utxos.iter().map(|p| p.0).collect::<Vec<_>>(),
                    "tokens": tx.tokens.iter().map(|p| p.0).collect::<Vec<_>>(),
                }
            }),
            Err(error) => json!({ "rejected": interleaving_error_json(error) }),
        }
    };
    Ok(answer)
}

/// Replay the caller's exact scheduled trace. Re-running the scheduler here
/// would repair a changed event and hide the first disabled transition.
fn verify_scheduled() -> Result<Value, Box<dyn std::error::Error>> {
    #[derive(Deserialize)]
    struct Scheduled {
        steps: Trace,
        statement: TransactionStatement,
    }

    let scheduled: Scheduled = serde_json::from_reader(io::stdin().lock())?;
    Ok(
        match QuintVerifier::new()?.verify_transaction(&scheduled.steps, &scheduled.statement) {
            Ok(()) => json!({ "outcome": "verified" }),
            Err(QuintError::RejectedStep { index, .. }) => {
                json!({ "outcome": "disabled", "index": index })
            }
            Err(QuintError::IncompleteExecution(_)) => json!({ "outcome": "incomplete" }),
            Err(error) => return Err(error.into()),
        },
    )
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let answer =
        match std::env::args().nth(1).as_deref() {
            Some("--commitment") => run_commitment()?,
            Some("--fold") => {
                json!({"digest": digest_blocks(serde_json::from_reader(io::stdin().lock())?)?})
            }
            Some("--trace-roots") => trace_roots()?,
            Some("--schedule") => run_schedule()?,
            Some("--verify-scheduled") => verify_scheduled()?,
            _ => return Err(
                "expected --commitment, --fold, --trace-roots, --schedule or --verify-scheduled"
                    .into(),
            ),
        };
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}
