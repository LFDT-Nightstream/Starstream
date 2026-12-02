//! Provisional native ledger reference for the architecture handoff cases.

use std::io;

use serde_json::Value;

mod constructor_identity;
#[path = "../../../../../interpret/kink/coordinator-calls/native.rs"]
mod coordinator_calls;
mod effect_scope_walk;
#[path = "../../../../../interpret/kink/effect-values/native.rs"]
mod effect_values;
#[path = "../../../../src/bin/starstream-native-oracle/fixture.rs"]
mod fixture;
mod input_setter_kinds;
mod loaded_token_trace;
mod mixed_token_trace;
#[path = "../../../../../interpret/kink/graph/exports/ordinary-helper/native.rs"]
mod ordinary_helper_exports;
#[path = "../../../../../interpret/kink/overflow/u64-checked/native.rs"]
mod checked_u64;
#[path = "../../../token-replay/native-recipient.rs"]
mod mint_payment_recipient;
#[path = "../../../token-replay/native-satisfiability.rs"]
mod mint_satisfiability;
#[path = "../../../../../../../starstream-proving-runtime/tests/common/mod.rs"]
#[allow(unexpected_cfgs, unused_imports)]
mod proving_harness;
mod signer_binding;
mod signer_token_statement;
mod token_bindings;
mod token_finalization;
mod token_trace;
mod tracing_invocation;
mod transaction_handoff;

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
    anyhow::ensure!(
        request["protocol"] == "kink-implementation/6",
        "unsupported KINK implementation protocol"
    );
    let inputs = &request["inputs"];
    let answer = match std::env::args().nth(1).as_deref() {
        None => transaction_handoff::observe(inputs).await?,
        Some("--tracing-invocation") => tracing_invocation::observe(inputs).await?,
        Some("--capture-signer-binding") => signer_binding::observe(inputs).await?,
        Some("--verify-signer-binding") => signer_binding::verify_projection(inputs)?,
        Some("--signer-token-native") => signer_token_statement::observe_native(inputs).await?,
        Some("--signer-token-trace") => signer_token_statement::observe_trace(inputs)?,
        Some("--token-bindings-native") => token_bindings::observe_native(inputs).await?,
        Some("--token-bindings-trace") => token_bindings::observe_projection(inputs)?,
        Some("--capture-token-trace") => token_trace::observe(inputs).await?,
        Some("--effect-scope-walk") => effect_scope_walk::observe(inputs).await?,
        Some("--coordinator-calls") => coordinator_calls::observe(inputs).await?,
        Some("--ordinary-helper-exports") => ordinary_helper_exports::observe(inputs).await?,
        Some("--checked-u64" | "--checked-integer") => checked_u64::observe(inputs, true)?,
        Some("--wrapping-integer") => checked_u64::observe(inputs, false)?,
        Some("--effect-values") => effect_values::observe(inputs).await?,
        Some("--flat-effect-value") => effect_values::encode(inputs)?,
        Some("--mint-payment-recipient") => mint_payment_recipient::observe(inputs).await?,
        Some("--mint-satisfiability") => mint_satisfiability::observe(inputs).await?,
        Some("--capture-loaded-token") => loaded_token_trace::observe(inputs).await?,
        Some("--capture-loaded-token-entry-storage") => loaded_token_trace::observe_entry_storage(inputs).await?,
        Some("--verify-loaded-token") => loaded_token_trace::verify_projection(inputs)?,
        Some("--capture-mixed-token") => mixed_token_trace::observe(inputs).await?,
        Some("--token-finalization-native") => token_finalization::observe_native(inputs).await?,
        Some("--token-finalization-trace") => token_finalization::observe_trace(inputs)?,
        Some("--constructor-identity") => constructor_identity::observe(inputs).await?,
        Some("--input-setter-kinds") => input_setter_kinds::observe(inputs)?,
        Some(other) => anyhow::bail!("unsupported native observation {other}"),
    };
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}
