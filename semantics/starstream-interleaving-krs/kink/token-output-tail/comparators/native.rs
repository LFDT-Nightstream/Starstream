use std::io;

use serde_json::{Value, json};
use starstream_interleaving_spec::{
    MethodHash, Step, Trace,
    interleaver::{InterleavingError, interleave_transaction_with_inputs},
};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let input: Value = serde_json::from_reader(io::stdin().lock())?;
    let traces: Vec<Trace> = serde_json::from_value(input["traces"].clone())?;
    let methods: Vec<Vec<MethodHash>> = serde_json::from_value(input["input_methods"].clone())?;
    let owners: Vec<u32> = serde_json::from_value(input["input_token_owners"].clone())?;
    let answer = match interleave_transaction_with_inputs(&traces, &methods, &owners) {
        Err(InterleavingError::MissingStorageRead { process, remaining }) => {
            json!({ "MissingStorageRead": { "process": process.0, "remaining": remaining } })
        }
        Ok(transaction) => {
            let reads = transaction
                .trace
                .0
                .iter()
                .filter_map(|step| match step {
                    Step::GetTokenStorage { interface, storage } => Some((interface, storage)),
                    _ => None,
                })
                .collect::<Vec<_>>();
            let [(interface, storage)] = reads.as_slice() else {
                return Err("expected one finalized token getter".into());
            };
            let [input_token] = transaction.statement.input_tokens.as_slice() else {
                return Err("expected one loaded token in the scheduler input".into());
            };
            let [output] = transaction.statement.output_tokens.as_slice() else {
                return Err("expected one token in the scheduler output".into());
            };
            if output.storage != storage.0 {
                return Err("getter and statement disagree on token storage".into());
            }
            let [token_process] = transaction.tokens.as_slice() else {
                return Err("expected one token process".into());
            };
            json!({
                "read": { "Read": { "interface": interface, "storage": storage } },
                "process": token_process.0,
                "execution": transaction.execution,
                "input_token": input_token,
                "output": output,
            })
        }
        Err(error) => return Err(error.into()),
    };
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}
