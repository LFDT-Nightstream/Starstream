use std::{collections::BTreeMap, fmt::Write, path::PathBuf};

use starstream_interleaving_spec::events::EventKind;

use super::Batch;
use crate::{
    Error,
    ccs::layout::COL_METHOD_DICTIONARY_LEN_BEFORE,
    ivc_state::{COROUTINE_ID_RADIX, CoroutineId, CoroutineKind, CurrPhase, TxPhase},
    memory::MemoryId,
    transaction_commitment,
};

mod verifier_fixtures;

/// Export the single-step circuit used by the batched prover as Lean modules.
pub fn export_lean() -> Result<BTreeMap<PathBuf, String>, Error> {
    let batch = Batch::new(1)?;
    let mut modules = pgl_application::export_lean(
        "StarstreamCircuit",
        &batch.relation,
        &batch.memory,
        &batch.continuity,
        |owner| format!("{owner:?}"),
        MemoryId::to_string,
    )?;
    modules.insert(
        "StarstreamCircuit/Encoding.lean".into(),
        export_state_encoding(),
    );
    modules.insert(
        "StarstreamCircuit/InitialState.lean".into(),
        export_initial_state(),
    );
    modules.insert(
        "StarstreamCircuit/VerifierFixtures.lean".into(),
        verifier_fixtures::export(),
    );
    Ok(modules)
}

/// The verifier's initial carried state for an empty method dictionary, in
/// continuity-link order, and the one column that depends on the dictionary.
fn export_initial_state() -> String {
    let values = super::proving::state_words(&super::proving::initial_state(&[]))
        .iter()
        .map(u64::to_string)
        .collect::<Vec<_>>()
        .join(", ");
    format!(
        "namespace StarstreamCircuit.InitialState\n\n\
         def emptyDictionary : List Nat := [{values}]\n\
         def dictionaryLengthColumn : Nat := {COL_METHOD_DICTIONARY_LEN_BEFORE}\n\n\
         end StarstreamCircuit.InitialState\n"
    )
}

fn export_state_encoding() -> String {
    let mut source = String::from("namespace StarstreamCircuit.Encoding\n\n");
    for phase in [TxPhase::Loading, TxPhase::Running, TxPhase::Finished] {
        writeln!(source, "def TxPhase.{phase:?} : Int := {}", phase as u8).unwrap();
    }
    for phase in [
        CurrPhase::Executing,
        CurrPhase::ConstructorExecuting,
        CurrPhase::Registering,
        CurrPhase::EffectHandlerExecuting,
        CurrPhase::CtorEnterPending,
        CurrPhase::CallEnterPending,
        CurrPhase::CallResultPending,
        CurrPhase::NewResourceHandlePending,
        CurrPhase::EffectHandlerPending,
        CurrPhase::EffectResumePending,
    ] {
        writeln!(source, "def CurrPhase.{phase:?} : Int := {}", phase.value()).unwrap();
    }
    for kind in [
        CoroutineKind::Coord,
        CoroutineKind::Utxo,
        CoroutineKind::Token,
    ] {
        writeln!(source, "def CoroutineKind.{kind:?} : Int := {}", kind.tag()).unwrap();
    }
    writeln!(
        source,
        "def packCoroutine (index tag : Int) : Int := {COROUTINE_ID_RADIX} * index + tag\n"
    )
    .unwrap();
    for index in [0, 1] {
        for (kind, id) in [
            (CoroutineKind::Coord, CoroutineId::Coord(index)),
            (CoroutineKind::Utxo, CoroutineId::Utxo(index)),
            (CoroutineKind::Token, CoroutineId::Token(index)),
        ] {
            let packed = id.checked_encoded().expect("sample coroutine ID fits");
            writeln!(
                source,
                "example : packCoroutine {index} CoroutineKind.{kind:?} = {packed} := by decide"
            )
            .unwrap();
        }
    }
    for (name, tag) in [
        ("Input", transaction_commitment::INPUT),
        ("InputMethod", transaction_commitment::INPUT_METHOD),
        ("Output", transaction_commitment::OUTPUT),
        ("OutputMethod", transaction_commitment::OUTPUT_METHOD),
        ("Consumed", transaction_commitment::CONSUMED),
        ("Coordinator", transaction_commitment::COORDINATOR),
        ("Finish", transaction_commitment::FINISH),
        ("Entry", transaction_commitment::ENTRY),
        ("OutputToken", transaction_commitment::OUTPUT_TOKEN),
    ] {
        writeln!(source, "def IoTag.{name} : Nat := {tag}").unwrap();
    }
    writeln!(source).unwrap();
    for kind in [
        EventKind::NewUtxo,
        EventKind::EnterConstructor,
        EventKind::YieldBegin,
        EventKind::RegisterMethod,
        EventKind::Return,
        EventKind::CallMethod,
        EventKind::EnterCall,
        EventKind::SetStorage,
        EventKind::GetStorage,
        EventKind::RaiseEffect,
        EventKind::EnterEffectHandler,
        EventKind::ExitEffectHandler,
        EventKind::ResumeEffect,
        EventKind::ReceiveNewResourceHandle,
        EventKind::ReceiveCallResult,
        EventKind::PushEffectHandlerFrame,
        EventKind::AddEffectHandler,
        EventKind::PopEffectHandlerFrame,
        EventKind::CallCoordinator,
        EventKind::AssertSignedBy,
        EventKind::Attach,
        EventKind::EnterAttach,
        EventKind::Upcast,
        EventKind::GetTokenStorage,
        EventKind::Mint,
        EventKind::EnterMint,
        EventKind::HasMethod,
    ] {
        writeln!(source, "def EventTag.{kind:?} : Nat := {}", kind.tag()).unwrap();
    }
    source.push_str("\nend StarstreamCircuit.Encoding\n");
    source
}
